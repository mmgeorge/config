//! Provider contract tests against an in-memory Claude Code peer.

mod compaction;
mod history;
mod interruption;
mod peer;
mod session;
mod steering;
mod turns;
mod usage;

use async_trait::async_trait;
use forge_provider_api::provider::Provider;
use forge_provider_api::submission::InputReceipt;
use forge_provider_api::{ProviderError, RecoveryToken, SubmissionId};
use forge_provider_claude::{ClaudeCommand, ClaudeLauncher, ClaudeProvider, ProcessIo};
use peer::{ControlResult, Frame, Reply};
use peer::{
    PeerHandler, PeerLauncher, lifecycle, result_interrupted, result_success, success, text_message,
};
use std::sync::{Arc, Mutex};

type Result<T, E = Box<dyn std::error::Error>> = std::result::Result<T, E>;

#[derive(Default)]
struct ReceiptState {
    sending: bool,
    accepted: bool,
    rejected: bool,
    /// The journal owner already retired this attempt, so it refuses a later rejection.
    retired: bool,
}

struct FixtureReceipt {
    id: SubmissionId,
    state: Mutex<ReceiptState>,
}

fn receipt(id: &str) -> Arc<FixtureReceipt> {
    Arc::new(FixtureReceipt {
        id: SubmissionId::try_from(id.to_owned()).unwrap(),
        state: Mutex::default(),
    })
}

#[async_trait]
impl InputReceipt for FixtureReceipt {
    fn id(&self) -> &SubmissionId {
        &self.id
    }
    fn attempt_id(&self) -> Result<forge_provider_api::DeliveryAttemptId, ProviderError> {
        Ok(forge_provider_api::DeliveryAttemptId::new(format!(
            "attempt-{}",
            self.id.as_str()
        ))?)
    }
    async fn record_sending(
        self: Arc<Self>,
        _: Option<RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.state.lock().unwrap().sending = true;
        Ok(())
    }
    async fn record_accepted(
        self: Arc<Self>,
        _: Option<RecoveryToken>,
    ) -> Result<(), ProviderError> {
        self.state.lock().unwrap().accepted = true;
        Ok(())
    }
    async fn record_rejected(self: Arc<Self>, _: ProviderError) -> Result<(), ProviderError> {
        let mut state = self.state.lock().unwrap();
        if state.retired {
            return Err(forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Persistence,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Persistence,
                forge_provider_api::FailureDisposition::Unchanged,
            )
            .into());
        }
        state.rejected = true;
        Ok(())
    }
    async fn record_failure(self: Arc<Self>, _: ProviderError) -> Result<(), ProviderError> {
        Ok(())
    }
}

/// Answer every permission request with one fixed decision.
struct FixedPermissions(forge_provider_api::permissions::PermissionResponse);

#[async_trait]
impl forge_provider_api::permissions::ProviderPermissions for FixedPermissions {
    async fn authorize(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: forge_provider_api::permissions::PermissionRequest,
    ) -> forge_provider_api::permissions::PermissionResponse {
        self.0.clone()
    }
    async fn before_tool(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
}

struct NoTools;

#[async_trait]
impl forge_provider_api::control::ProviderTools for NoTools {
    async fn call(
        &self,
        _: &forge_provider_api::InvocationScope,
        _: forge_provider_api::control::ToolCall,
    ) -> Result<String, ProviderError> {
        Err(ProviderError::Cancelled)
    }
}

struct OpenTurnControl;

#[async_trait]
impl forge_provider_api::turn_control::TurnControl for OpenTurnControl {
    async fn before_send(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn receive(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn close(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn status(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::turn_control::HostTurnStatus, ProviderError> {
        Ok(forge_provider_api::turn_control::HostTurnStatus {
            replay_safe: false,
            cancelled: false,
            error: None,
        })
    }
}

/// Hold every prompt before dispatch, as the host does while its baseline checkpoint is captured.
#[derive(Default)]
struct HeldTurnControl {
    /// Signals that a prompt reached the hold.
    entered: tokio::sync::Notify,
}

#[async_trait]
impl forge_provider_api::turn_control::TurnControl for HeldTurnControl {
    async fn before_send(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), ProviderError> {
        self.entered.notify_one();
        std::future::pending().await
    }
    async fn receive(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn close(&self, _: &forge_provider_api::InvocationScope) -> Result<(), ProviderError> {
        Ok(())
    }
    async fn status(
        &self,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::turn_control::HostTurnStatus, ProviderError> {
        Ok(forge_provider_api::turn_control::HostTurnStatus {
            replay_safe: false,
            cancelled: false,
            error: None,
        })
    }
}

struct SettledHostEffects;

#[async_trait]
impl forge_provider_api::session::ProviderHostEffects for SettledHostEffects {
    async fn settle_foreground(
        &self,
        _: &forge_provider_api::session::BindingId,
        _: &forge_provider_api::InvocationScope,
    ) -> Result<(), forge_provider_api::session::HostEffectFailure> {
        Ok(())
    }
}

fn operation_context() -> forge_provider_api::OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    forge_provider_api::OperationContext::new(
        forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string()).unwrap(),
        std::time::Duration::from_secs(10),
        cancellation,
    )
    .unwrap()
}

/// Build the context Harness gives a stop's collection and a steer, which carry no deadline of
/// their own, so only the adapter's bounds can end them.
fn unbounded_context() -> forge_provider_api::OperationContext {
    let (_, cancellation) = forge_provider_api::OperationCancellation::channel();
    forge_provider_api::OperationContext::unbounded(
        forge_provider_api::OperationId::new(uuid::Uuid::new_v4().to_string()).unwrap(),
        cancellation,
    )
}

fn session_request(workspace: &std::path::Path) -> forge_provider_api::SessionRequest {
    forge_provider_api::SessionRequest {
        thread_id: forge_provider_api::testing::root_thread("claude-owner"),
        mode: forge_provider_api::SessionMode::Interactive,
        workspace: workspace.to_string_lossy().into_owned(),
        history: forge_provider_api::SessionHistory::Durable { resume: None },
        configuration: forge_provider_api::SessionConfiguration {
            model: Default::default(),
            access: forge_provider_api::access::AccessPolicy {
                sandbox: false,
                ..Default::default()
            },
            approval: forge_provider_api::approval::ApprovalMode::Ask,
            resources: Default::default(),
        },
        resource_lease: None,
        tools: Vec::new(),
        tool_endpoint: None,
        system_instructions: "fixture system".into(),
    }
}

fn prompt_request(
    binding: &forge_provider_api::BindingId,
    turn: &str,
    receipt: Arc<FixtureReceipt>,
    permission: forge_provider_api::permissions::PermissionResponse,
) -> forge_provider_api::session::PromptRequest {
    owner_prompt("claude-owner", binding, turn, receipt, permission)
}

fn owner_prompt(
    owner: &str,
    binding: &forge_provider_api::BindingId,
    turn: &str,
    receipt: Arc<FixtureReceipt>,
    permission: forge_provider_api::permissions::PermissionResponse,
) -> forge_provider_api::session::PromptRequest {
    let scope = forge_provider_api::InvocationScope::new(
        forge_provider_api::testing::root_thread(owner),
        turn,
    );
    let (dispatch, _) = forge_provider_api::submission::DispatchReporter::channel(
        binding.clone(),
        scope.clone(),
        receipt.id.clone(),
        receipt.attempt_id().unwrap(),
    );
    forge_provider_api::session::PromptRequest {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id().unwrap(),
        scope,
        dispatch,
        execution: forge_provider_api::ExecutionMode::Default,
        configuration: forge_provider_api::session::InvocationConfiguration {
            agent_overrides: Default::default(),
            model: forge_provider_api::session::ModelSelection::default(),
            access: forge_provider_api::access::AccessPolicy {
                sandbox: false,
                ..Default::default()
            },
            approval: forge_provider_api::approval::ApprovalMode::Ask,
        },
        tools: Vec::new(),
        tool_endpoint: None,
        resource_lease: None,
        submission_id: receipt.id.clone(),
        attempt_id: receipt.attempt_id().unwrap(),
        input: forge_provider_api::forge::TurnInput::user(
            forge_provider_api::input::PromptInput::Text("hello".into()),
        ),
        recovered_inputs: Vec::new(),
        context: Default::default(),
        attachments: Default::default(),
        receipt,
        permissions: Arc::new(FixedPermissions(permission)),
        provider_tools: Arc::new(NoTools),
        turn_control: Arc::new(OpenTurnControl),
        host_effects: Arc::new(SettledHostEffects),
    }
}

fn steering_request(
    scope: forge_provider_api::InvocationScope,
    text: &str,
) -> forge_provider_api::session::SteeringRequest {
    forge_provider_api::session::SteeringRequest {
        dispatch: None,
        scope,
        input: forge_provider_api::forge::TurnInput::user(
            forge_provider_api::input::PromptInput::Text(text.into()),
        ),
        attachments: Default::default(),
        delivery: forge_provider_api::session::SteeringDelivery::Context,
    }
}

/// Collect events until the turn completes, returning them and the completed turn.
async fn until_completed(
    stream: &mut forge_provider_api::ProviderEventStream,
) -> (
    Vec<forge_provider_api::ProviderEvent>,
    forge_provider_api::CompletedTurn,
) {
    let mut events = Vec::new();
    loop {
        let envelope = stream.recv().await.unwrap().unwrap();
        if let forge_provider_api::ProviderEvent::Turn {
            event: forge_provider_api::TurnEvent::Completed(completed),
            ..
        } = &envelope.event
        {
            return (events, completed.clone());
        }
        events.push(envelope.event);
    }
}

/// Concatenate the streamed message text of every item, in event order.
fn streamed_text(events: &[forge_provider_api::ProviderEvent]) -> String {
    use forge_provider_api::message::{ItemEvent, ItemStart, MessageItemEvent};
    events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Item { event, .. } => match event {
                ItemEvent::Started(ItemStart::AgentMessage(start)) => Some(start.text.as_str()),
                ItemEvent::Message {
                    event: MessageItemEvent::Delta(text),
                } => Some(text.as_str()),
                _ => None,
            },
            _ => None,
        })
        .collect()
}

/// Wait until the first assistant message item starts.
async fn until_message(stream: &mut forge_provider_api::ProviderEventStream) {
    loop {
        let envelope = stream.recv().await.unwrap().unwrap();
        if matches!(
            envelope.event,
            forge_provider_api::ProviderEvent::Item {
                event: forge_provider_api::message::ItemEvent::Started(
                    forge_provider_api::message::ItemStart::AgentMessage(_)
                ),
                ..
            }
        ) {
            return;
        }
    }
}

fn classifications(events: &[forge_provider_api::ProviderEvent]) -> Vec<String> {
    events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Item {
                event:
                    forge_provider_api::message::ItemEvent::Message {
                        event: forge_provider_api::message::MessageItemEvent::Classified(class),
                    },
                ..
            } => Some(format!("{class:?}")),
            _ => None,
        })
        .collect()
}

/// Treat a user frame Forge writes as a prompt, not a control or other input.
fn user_uuid(frame: &Frame) -> Option<String> {
    (frame.kind == "user").then(|| frame.uuid.clone())
}

/// Answer each prompt with one streamed reply and a successful result.
fn answering_peer(chunks: &'static [&'static str]) -> PeerHandler {
    Box::new(move |frame| {
        let uuid = user_uuid(frame)?;
        let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
        frames.extend(text_message("msg-1", chunks));
        frames.push(lifecycle(&uuid, "completed"));
        frames.push(result_success());
        Some(frames)
    })
}

async fn open(
    launcher: Arc<PeerLauncher>,
    workspace: &std::path::Path,
) -> (ClaudeProvider, forge_provider_api::OpenedSession) {
    let provider = ClaudeProvider::with_launcher(launcher, workspace.join("runtime"));
    let opened = provider
        .thread_open(operation_context(), session_request(workspace))
        .await
        .unwrap();
    (provider, opened)
}

#[tokio::test]
async fn closing_a_binding_preserves_the_sibling_cli() {
    use forge_provider_api::provider::Provider;

    let workspace = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| answering_peer(&["sibling survived"]));
    let (provider, mut sibling) = open(launcher, workspace.path()).await;
    let mut stopped_request = session_request(workspace.path());
    stopped_request.thread_id = forge_provider_api::testing::root_thread("claude-stopped");
    let stopped = provider
        .thread_open(operation_context(), stopped_request)
        .await
        .unwrap();

    provider
        .thread_close(operation_context(), &stopped.binding.id)
        .await
        .unwrap();
    start_prompt(&provider, &sibling.binding.id, "sibling prompt").await;
    let (events, completed) = until_completed(&mut sibling.events).await;
    assert!(matches!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed { .. }
    ));
    assert_eq!(streamed_text(&events), "sibling survived");

    provider.shutdown(operation_context()).await.unwrap();
    drop(stopped.events);
}

fn cancel_request(scope: forge_provider_api::InvocationScope) -> forge_provider_api::CancelRequest {
    forge_provider_api::CancelRequest {
        scope,
        input: forge_provider_api::operations::InterruptInput::Retain,
    }
}

fn pending_start(
    provider: &ClaudeProvider,
    binding: &forge_provider_api::BindingId,
    context: forge_provider_api::OperationContext,
    request: forge_provider_api::PromptRequest,
) -> tokio::task::JoinHandle<Result<forge_provider_api::InputAcceptance, ProviderError>> {
    let provider = provider.clone();
    let binding = binding.clone();
    tokio::spawn(async move { provider.turn_start(context, &binding, request).await })
}

async fn interrupt(
    provider: &ClaudeProvider,
    binding: &forge_provider_api::BindingId,
    scope: forge_provider_api::InvocationScope,
) {
    provider
        .turn_interrupt(operation_context(), binding, cancel_request(scope))
        .await
        .unwrap();
}

async fn steer(
    provider: &ClaudeProvider,
    binding: &forge_provider_api::BindingId,
    request: forge_provider_api::session::SteeringRequest,
) {
    provider
        .turn_steer(operation_context(), binding, request)
        .await
        .unwrap();
}

fn first_reply(uuids: &[String]) -> Vec<Reply> {
    let mut frames = vec![
        lifecycle(&uuids[0], "queued"),
        lifecycle(&uuids[0], "started"),
    ];
    frames.extend(text_message("msg-1", &["first"]));
    frames
}

/// Run one prompt on `binding`, interrupting it once its answer starts when `interrupt` is set.
async fn run_turn(
    provider: &ClaudeProvider,
    opened: &mut forge_provider_api::OpenedSession,
    turn: &str,
    interrupted: bool,
) -> forge_provider_api::CompletedTurn {
    let binding = opened.binding.id.clone();
    let scope = start_prompt(provider, &binding, turn).await;
    if interrupted {
        until_message(&mut opened.events).await;
        interrupt(provider, &binding, scope).await;
    }
    until_completed(&mut opened.events).await.1
}

/// Answer prompts with one reply each and acknowledge notes, which run no model turn.
fn noting_peer() -> PeerHandler {
    Box::new(|frame| {
        let uuid = user_uuid(frame)?;
        if frame.should_query == Some(false) {
            return Some(vec![
                lifecycle(&uuid, "queued"),
                lifecycle(&uuid, "completed"),
            ]);
        }
        let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
        frames.extend(text_message("msg-1", &["ok"]));
        frames.push(lifecycle(&uuid, "completed"));
        frames.push(result_success());
        Some(frames)
    })
}

/// Produces one user frame's replies from every input uuid written so far.
type ScriptedReply = fn(&[String]) -> Vec<Reply>;

/// Answer the nth user frame with `script[n]`, given every input uuid written so far, and end an
/// interrupted turn the way the CLI does.
fn scripted_peer(script: Vec<ScriptedReply>) -> Arc<PeerLauncher> {
    let script = Arc::new(script);
    PeerLauncher::new(move || {
        let script = script.clone();
        let mut uuids = Vec::new();
        Box::new(move |frame| {
            if frame.request.subtype == "interrupt" {
                return Some(vec![
                    success(frame.request_id.clone(), ControlResult::Acknowledged {}),
                    result_interrupted(),
                ]);
            }
            uuids.push(user_uuid(frame)?);
            Some(
                script
                    .get(uuids.len() - 1)
                    .map_or_else(Vec::new, |step| step(&uuids)),
            )
        })
    })
}

/// Steer under a tracked receipt, the delivery whose consumption Harness waits for.
fn tracked_steering(
    scope: forge_provider_api::InvocationScope,
    text: &str,
    id: &str,
) -> forge_provider_api::session::SteeringRequest {
    forge_provider_api::session::SteeringRequest {
        dispatch: None,
        delivery: forge_provider_api::session::SteeringDelivery::Tracked {
            receipt: receipt(id),
        },
        ..steering_request(scope, text)
    }
}

/// Summarize events as streamed text and consumed user inputs, in arrival order.
fn consumption_trace(events: &[forge_provider_api::ProviderEvent]) -> Vec<String> {
    use forge_provider_api::message::{ItemCompletion, ItemEvent, ItemStart, MessageItemEvent};
    events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Item { event, .. } => match event {
                ItemEvent::Started(ItemStart::UserMessage(start)) => Some(format!(
                    "user {} {}",
                    start.text,
                    start
                        .submission_id
                        .as_ref()
                        .map_or("-", SubmissionId::as_str)
                )),
                ItemEvent::Completed(ItemCompletion::UserMessage(_)) => Some("user done".into()),
                ItemEvent::Started(ItemStart::AgentMessage(start)) if !start.text.is_empty() => {
                    Some(start.text.as_ref().clone())
                }
                ItemEvent::Message {
                    event: MessageItemEvent::Delta(text),
                } => Some(text.clone()),
                _ => None,
            },
            _ => None,
        })
        .collect()
}

async fn start_prompt(
    provider: &ClaudeProvider,
    binding: &forge_provider_api::BindingId,
    turn: &str,
) -> forge_provider_api::InvocationScope {
    let request = prompt_request(
        binding,
        turn,
        receipt(turn),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    let scope = request.scope.clone();
    provider
        .turn_start(operation_context(), binding, request)
        .await
        .unwrap();
    scope
}

/// Count the `get_context_usage` requests Forge has written.
fn context_queries(launcher: &PeerLauncher) -> usize {
    launcher
        .frames("control_request")
        .iter()
        .filter(|frame| frame.request.subtype == "get_context_usage")
        .count()
}
