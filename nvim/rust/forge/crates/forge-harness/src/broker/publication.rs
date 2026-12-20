use crate::provider::ScopeOwner;
use serde::{Deserialize, Serialize};

use crate::provider::PermissionApprovalEvent;
use crate::provider::{HarnessEvent, ProviderEvent};

impl super::HarnessBroker {
    /// Consume the prompt token once and retain its ordered admission publication.
    pub(crate) fn prepare_prompt_admission(
        &mut self,
        admitted: bool,
    ) -> crate::error::Result<super::AppliedProviderEvent> {
        let Some((document, token)) = self.prompt_admission.take() else {
            return Ok(super::AppliedProviderEvent::None);
        };
        let transition = if let Some(document) = document {
            self.presentation
                .lock()
                .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))?
                .complete_submission(&document, token, admitted)?
        } else {
            Some(SubmissionUpdate {
                document: None,
                token,
                state: if admitted {
                    SendAttemptState::Accepted
                } else {
                    SendAttemptState::Rejected
                },
            })
        };
        Ok(match transition {
            Some(transition) => {
                super::AppliedProviderEvent::Update(SessionUpdate::Submission { transition })
            }
            None => super::AppliedProviderEvent::None,
        })
    }
}

/// Classify a presentation diagnostic without granting lifecycle authority.
#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DiagnosticSeverity {
    Info,
    Warning,
    Error,
}
/// Preserve typed failure category and its original operational and native owners.
#[derive(Clone, Debug, Serialize)]
pub struct DiagnosticView {
    pub kind: forge_provider_api::ProviderFailureKind,
    pub message: forge_provider_api::SanitizedMessage,
    pub severity: DiagnosticSeverity,
    pub scope: crate::provider::EventScope,
    pub native_scope: forge_provider_api::WarningScope,
}
impl DiagnosticView {
    /// Present a typed failure at its original native address.
    pub fn failure(
        scope: crate::provider::EventScope,
        native_scope: forge_provider_api::WarningScope,
        failure: &forge_provider_api::ProviderFailure,
        message: Option<&str>,
    ) -> Self {
        Self {
            kind: failure.kind(),
            message: message
                .and_then(|text| forge_provider_api::SanitizedMessage::new(text).ok())
                .unwrap_or_else(|| {
                    forge_provider_api::SanitizedMessage::new(failure.to_string())
                        .expect("typed failure display is nonempty")
                }),
            severity: DiagnosticSeverity::Error,
            scope,
            native_scope,
        }
    }
}

pub(crate) enum LiveUpdate {
    QuestionWaitChanged(Option<crate::question::QuestionRows>),
    Notification(Box<SessionUpdate>),
}

impl From<SessionUpdate> for LiveUpdate {
    fn from(update: SessionUpdate) -> Self {
        Self::Notification(Box::new(update))
    }
}

#[derive(Debug)]
pub enum SessionUpdate {
    /// Invalidate check catalogs after a committed check update.
    ChecksChanged,
    /// Publish adapter-owned terminal inventory independently of foreground work.
    Terminals {
        inventory: forge_provider_api::terminal::TerminalInventory,
    },
    ExecutionState {
        snapshot: Box<super::BrokerSnapshot>,
    },
    Submission {
        transition: SubmissionUpdate,
    },
    Approval {
        execution_owner: crate::provider::ThreadOwner,
        execution_kind: crate::provider::ApprovalExecutionKind,
        update: Box<PermissionApprovalEvent>,
    },
    Agent {
        snapshot: super::AgentSnapshot,
    },
    Runtime {
        session_id: String,
        runtime: crate::provider::ProviderRuntime,
    },
    ContextUsage {
        usage: crate::session::ContextUsage,
    },
    /// Publish the committed snapshot after confirmed model-context replacement.
    ContextCompacted {
        snapshot: Box<super::BrokerSnapshot>,
    },
    TurnStarted {
        address: crate::provider::TurnAddress,
    },
    TurnStatus {
        message: Option<forge_provider_api::SanitizedMessage>,
    },
    Timeline {
        update: TimelineUpdate,
    },
    PlanProgress {
        progress: PlanProgressUpdate,
    },
    DocumentChanged {
        patch: crate::timeline::stream::TimelinePatch,
    },
    Configuration {
        snapshot: Box<super::BrokerSnapshot>,
        operation_id: Option<String>,
        catalog: Box<crate::provider::ProviderCatalogRequest>,
    },
    /// Publish cleanup observation without claiming execution failure or settlement.
    CleanupProgress {
        operation_id: String,
        policy: forge_provider_api::CleanupPolicy,
        progress: forge_provider_api::CleanupProgress,
    },
    Diagnostic {
        diagnostic: DiagnosticView,
    },
    CheckFailure {
        run_id: String,
        error: String,
    },
}

pub use forge_session_view::presentation::{SendAttemptState, SubmissionUpdate};

#[derive(Clone, Debug)]
pub enum TimelineUpdate {
    Node {
        prompt: Option<Box<crate::exchange::ExchangeInput>>,
    },
    Wait {
        exchange_id: String,
        wait: Option<crate::exchange::ActiveWait>,
    },
}

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanProgressUpdate {
    pub execution_id: String,
    pub revision: u32,
    pub progress: crate::plan::execution::SemanticProgress,
}

impl SessionUpdate {
    /// Identify display updates whose loss leaves execution and receipt ownership intact.
    pub(crate) fn is_observation(&self) -> bool {
        match self {
            Self::Agent { .. }
            | Self::Terminals { .. }
            | Self::ContextUsage { .. }
            | Self::TurnStatus { .. }
            | Self::Timeline { .. }
            | Self::CleanupProgress { .. }
            | Self::Diagnostic { .. } => true,
            Self::DocumentChanged { patch } => !matches!(
                patch.notification().status(),
                Some(crate::session::state_machine::SessionPhase::Working {
                    activity: crate::session::state_machine::WorkflowActivity::HandingOff,
                    ..
                })
            ),
            Self::ChecksChanged
            | Self::ExecutionState { .. }
            | Self::Submission { .. }
            | Self::Approval { .. }
            | Self::Runtime { .. }
            | Self::ContextCompacted { .. }
            | Self::TurnStarted { .. }
            | Self::PlanProgress { .. }
            | Self::Configuration { .. }
            | Self::CheckFailure { .. } => false,
        }
    }

    /// Project already attributed native and host observations into editor notifications.
    pub fn from_observation(observation: &HarnessEvent) -> Option<Self> {
        use crate::provider::HostEvent;
        use forge_provider_api::{
            ProviderConnectionEvent, ProviderNoticeSeverity, ProviderWarningKind, ThreadEvent,
            TurnEvent,
        };
        match observation {
            HarnessEvent::Native { scope, event, .. } => match event.as_ref() {
                ProviderEvent::Provider { event } => match event {
                    ProviderConnectionEvent::CapabilitiesChanged(_) => None,
                    ProviderConnectionEvent::Warning(warning) => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView {
                            kind: match warning.kind {
                                ProviderWarningKind::NativeNotice { category } => category,
                                _ => forge_provider_api::ProviderFailureKind::Unknown,
                            },
                            message: warning.message.clone(),
                            severity: match warning.severity {
                                ProviderNoticeSeverity::Info => DiagnosticSeverity::Info,
                                ProviderNoticeSeverity::Warning => DiagnosticSeverity::Warning,
                                ProviderNoticeSeverity::Error => DiagnosticSeverity::Error,
                            },
                            scope: scope.clone(),
                            native_scope: warning.scope.clone(),
                        },
                    }),
                    ProviderConnectionEvent::Unavailable(unavailable) => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView {
                            kind: unavailable.failure.kind(),
                            message: unavailable.message.clone(),
                            severity: DiagnosticSeverity::Error,
                            scope: scope.clone(),
                            native_scope: forge_provider_api::WarningScope::Provider,
                        },
                    }),
                },
                ProviderEvent::Thread { thread_id, event } => match event {
                    ThreadEvent::Error { error, message } => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView::failure(
                            scope.clone(),
                            forge_provider_api::WarningScope::Thread {
                                thread_id: thread_id.clone(),
                            },
                            error,
                            message.as_deref(),
                        ),
                    }),
                    ThreadEvent::TerminalsUpdated(Ok(inventory)) => Some(Self::Terminals {
                        inventory: inventory.clone(),
                    }),
                    ThreadEvent::TerminalsUpdated(Err(error)) => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView::failure(
                            scope.clone(),
                            forge_provider_api::WarningScope::Thread {
                                thread_id: thread_id.clone(),
                            },
                            error,
                            None,
                        ),
                    }),
                    ThreadEvent::ContextUsage(report) => {
                        crate::session::ContextUsage::from_report(report)
                            .map(|usage| Self::ContextUsage { usage })
                    }
                    ThreadEvent::IdentityResolved(_) | ThreadEvent::CompactionUpdated { .. } => {
                        None
                    }
                },
                ProviderEvent::Turn {
                    thread_id,
                    turn_id,
                    event,
                } => match event {
                    TurnEvent::Started(_) => {
                        scope.invocation().map(|invocation| Self::TurnStarted {
                            address: crate::provider::TurnAddress {
                                scope: invocation.clone(),
                                thread_id: thread_id.clone(),
                                turn_id: turn_id.clone(),
                            },
                        })
                    }
                    TurnEvent::Error { error, message } => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView::failure(
                            scope.clone(),
                            forge_provider_api::WarningScope::Turn {
                                thread_id: thread_id.clone(),
                                turn_id: turn_id.clone(),
                            },
                            error,
                            message.as_deref(),
                        ),
                    }),
                    TurnEvent::Completed(_)
                    | TurnEvent::Status(_)
                    | TurnEvent::ModelResolved(_)
                    | TurnEvent::Usage(_)
                    | TurnEvent::InstructionRead(_)
                    | TurnEvent::TodosChanged => None,
                },
                ProviderEvent::Item { .. } | ProviderEvent::Agent { .. } => None,
            },
            HarnessEvent::Host { scope, event } => match event {
                HostEvent::PermissionApproval {
                    execution_kind,
                    event,
                } => Some(Self::Approval {
                    execution_owner: scope.owner().clone(),
                    execution_kind: *execution_kind,
                    update: Box::new(event.clone()),
                }),
                HostEvent::Failure { failure, message } => Some(Self::Diagnostic {
                    diagnostic: DiagnosticView {
                        kind: failure.kind(),
                        message: message.clone(),
                        severity: DiagnosticSeverity::Error,
                        scope: scope.clone(),
                        native_scope: forge_provider_api::WarningScope::Provider,
                    },
                }),
                HostEvent::DirectoryAccessGranted(_)
                | HostEvent::CapabilitiesNegotiated { .. }
                | HostEvent::RetryUpdated { .. }
                | HostEvent::SkillRead { .. } => None,
            },
        }
    }

    pub fn wakes_input(&self) -> bool {
        matches!(self, Self::ExecutionState { .. } | Self::TurnStarted { .. })
    }
}

/// Serialize the client-facing envelope once, after selecting the update's concrete data.
#[derive(Serialize)]
struct Notification<'a, Data> {
    kind: &'static str,
    text: Option<&'a str>,
    data: Data,
}

#[derive(Serialize)]
struct Approval<'a, Request> {
    execution_owner: &'a crate::provider::ThreadOwner,
    execution_kind: crate::provider::ApprovalExecutionKind,
    #[serde(flatten)]
    request: &'a Request,
}

#[derive(Serialize)]
struct ConfigurationApplied<'a> {
    snapshot: &'a super::BrokerSnapshot,
    operation_id: &'a Option<String>,
}

#[derive(Serialize)]
struct ResolvedRuntime<'a> {
    session_id: &'a str,
    provider: &'a str,
    model: &'a Option<String>,
}

#[derive(Serialize)]
struct TimelineNode<'a> {
    node: PromptNode<'a>,
}
#[derive(Serialize)]
struct PromptNode<'a> {
    prompt: &'a Option<Box<crate::exchange::ExchangeInput>>,
}
#[derive(Serialize)]
struct TimelineWait<'a> {
    exchange_id: &'a str,
    wait: &'a Option<crate::exchange::ActiveWait>,
}

#[derive(Serialize)]
struct CleanupNotice<'a> {
    operation_id: &'a str,
    policy: &'static str,
    state: &'static str,
    message: &'a str,
}

#[derive(Serialize)]
struct DiagnosticDetails<'a> {
    kind: forge_provider_api::ProviderFailureKind,
    severity: DiagnosticSeverity,
    scope: &'a crate::provider::EventScope,
    native_scope: &'a forge_provider_api::WarningScope,
}

#[derive(Serialize)]
struct CheckFailure<'a> {
    run_id: &'a str,
    error: &'a str,
}

#[derive(Serialize)]
struct ChecksChanged {}

impl Serialize for SessionUpdate {
    /// Select the wire payload at the final destination, including nested progress reports.
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        fn notify<S: serde::Serializer>(
            serializer: S,
            kind: &'static str,
            text: Option<&str>,
            data: impl Serialize,
        ) -> Result<S::Ok, S::Error> {
            Notification { kind, text, data }.serialize(serializer)
        }
        match self {
            SessionUpdate::ChecksChanged => {
                notify(serializer, "checks_changed", None, ChecksChanged {})
            }
            SessionUpdate::Terminals { inventory } => notify(
                serializer,
                "terminals_changed",
                None,
                crate::provider::terminal_status::BackgroundTerminalStatus::from_inventory(
                    inventory.clone(),
                ),
            ),
            SessionUpdate::ExecutionState { snapshot } => notify(
                serializer,
                "execution_state",
                None,
                super::SessionChanged { snapshot },
            ),
            SessionUpdate::Submission { transition } => {
                notify(serializer, "prompt_submission", None, transition)
            }
            SessionUpdate::Approval {
                execution_owner,
                execution_kind,
                update,
            } => match update.as_ref() {
                PermissionApprovalEvent::Requested(request) => notify(
                    serializer,
                    "approval_requested",
                    None,
                    Approval {
                        execution_owner,
                        execution_kind: *execution_kind,
                        request,
                    },
                ),
                PermissionApprovalEvent::Resolved(request) => notify(
                    serializer,
                    "approval_resolved",
                    None,
                    Approval {
                        execution_owner,
                        execution_kind: *execution_kind,
                        request,
                    },
                ),
                PermissionApprovalEvent::Cancelled(request) => notify(
                    serializer,
                    "approval_cancelled",
                    None,
                    Approval {
                        execution_owner,
                        execution_kind: *execution_kind,
                        request,
                    },
                ),
            },
            SessionUpdate::Agent { snapshot } => {
                notify(serializer, "agent_updated", None, snapshot)
            }
            SessionUpdate::Runtime {
                session_id,
                runtime,
            } => notify(
                serializer,
                "runtime_resolved",
                None,
                ResolvedRuntime {
                    session_id,
                    provider: &runtime.provider,
                    model: &runtime.model,
                },
            ),
            SessionUpdate::ContextUsage { usage } => {
                notify(serializer, "context_usage", None, usage)
            }
            SessionUpdate::ContextCompacted { snapshot } => {
                notify(serializer, "context_compacted", None, snapshot)
            }
            SessionUpdate::TurnStarted { address } => {
                notify(serializer, "turn_started", None, address)
            }
            SessionUpdate::TurnStatus { message } => notify(
                serializer,
                "turn_status",
                message.as_ref().map(forge_provider_api::SanitizedMessage::as_str),
                (),
            ),
            SessionUpdate::Timeline { update } => match update {
                TimelineUpdate::Node { prompt } => notify(
                    serializer,
                    "timeline_node_updated",
                    None,
                    TimelineNode {
                        node: PromptNode { prompt },
                    },
                ),
                TimelineUpdate::Wait { exchange_id, wait } => notify(
                    serializer,
                    "timeline_wait_updated",
                    None,
                    TimelineWait { exchange_id, wait },
                ),
            },
            SessionUpdate::PlanProgress { progress } => {
                notify(serializer, "plan_execution_progress", None, progress)
            }
            SessionUpdate::DocumentChanged { patch } => patch.notification().serialize(serializer),
            SessionUpdate::Configuration {
                snapshot,
                operation_id,
                ..
            } => notify(
                serializer,
                "configuration_applied",
                None,
                ConfigurationApplied {
                    snapshot,
                    operation_id,
                },
            ),
            SessionUpdate::CleanupProgress {
                operation_id,
                policy,
                progress,
            } => {
                let message = policy.message(*progress);
                notify(
                    serializer,
                    "cleanup_progress",
                    Some(message),
                    CleanupNotice {
                        operation_id,
                        policy: match policy {
                            forge_provider_api::CleanupPolicy::Cancellation => "cancellation",
                            forge_provider_api::CleanupPolicy::Close => "close",
                        },
                        state: match progress {
                            forge_provider_api::CleanupProgress::Pending => "pending",
                            forge_provider_api::CleanupProgress::TimedOut => "timed_out",
                        },
                        message,
                    },
                )
            }
            SessionUpdate::Diagnostic { diagnostic } => notify(
                serializer,
                "error",
                Some(&diagnostic.message.to_string()),
                DiagnosticDetails {
                    kind: diagnostic.kind,
                    severity: diagnostic.severity,
                    scope: &diagnostic.scope,
                    native_scope: &diagnostic.native_scope,
                },
            ),
            SessionUpdate::CheckFailure { run_id, error } => notify(
                serializer,
                "checks_configuration_error",
                None,
                CheckFailure { run_id, error },
            ),
        }
    }
}

/// Translate one committed update into its client event without parsing its encoded kind.
pub(crate) fn encode_session_event(
    session: &str,
    update: &SessionUpdate,
) -> Result<forge_protocol::message::SessionEvent, serde_json::Error> {
    use forge_protocol::{contract::SessionEventName, message::SessionEvent};
    match update {
        SessionUpdate::ContextCompacted { snapshot } => SessionEvent::new(
            session.to_owned(),
            SessionEventName::ContextCompacted,
            snapshot,
        ),
        SessionUpdate::ExecutionState { snapshot } => SessionEvent::new(
            session.to_owned(),
            SessionEventName::SessionChanged,
            super::SessionChanged { snapshot },
        ),
        SessionUpdate::Configuration {
            snapshot,
            operation_id,
            ..
        } => SessionEvent::new(
            session.to_owned(),
            SessionEventName::SessionConfigured,
            ConfigurationApplied {
                snapshot,
                operation_id,
            },
        ),
        SessionUpdate::DocumentChanged { patch } => SessionEvent::new(
            session.to_owned(),
            SessionEventName::DocumentChanged,
            patch.notification(),
        ),
        SessionUpdate::ChecksChanged => SessionEvent::new(
            session.to_owned(),
            SessionEventName::ChecksChanged,
            ChecksChanged {},
        ),
        SessionUpdate::Terminals { .. }
        | SessionUpdate::Submission { .. }
        | SessionUpdate::Approval { .. }
        | SessionUpdate::Agent { .. }
        | SessionUpdate::Runtime { .. }
        | SessionUpdate::ContextUsage { .. }
        | SessionUpdate::TurnStarted { .. }
        | SessionUpdate::TurnStatus { .. }
        | SessionUpdate::Timeline { .. }
        | SessionUpdate::PlanProgress { .. }
        | SessionUpdate::CleanupProgress { .. }
        | SessionUpdate::Diagnostic { .. }
        | SessionUpdate::CheckFailure { .. } => {
            SessionEvent::new(session.to_owned(), SessionEventName::ProviderEvent, update)
        }
    }
}

#[derive(Clone)]
pub struct SessionUpdateSink(tokio::sync::mpsc::Sender<SessionPublication>);

pub struct SessionUpdateStream(tokio::sync::mpsc::Receiver<SessionPublication>);

enum SessionPublication {
    Update(Box<SessionUpdate>),
    Flush(tokio::sync::oneshot::Sender<()>),
}

pub fn channel() -> (SessionUpdateSink, SessionUpdateStream) {
    let (sender, receiver) = tokio::sync::mpsc::channel(32);
    (SessionUpdateSink(sender), SessionUpdateStream(receiver))
}

impl SessionUpdateSink {
    pub async fn send_wait(&self, update: SessionUpdate) -> Result<(), std::io::Error> {
        self.0
            .send(SessionPublication::Update(Box::new(update)))
            .await
            .map_err(|_| {
                std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "session notification receiver closed",
                )
            })
    }

    /// Wait until the consumer has processed all preceding updates.
    pub async fn flush(&self) -> Result<(), std::io::Error> {
        let (reply, received) = tokio::sync::oneshot::channel();
        self.0
            .send(SessionPublication::Flush(reply))
            .await
            .map_err(|_| {
                std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "session notification receiver closed",
                )
            })?;
        received.await.map_err(|_| {
            std::io::Error::new(
                std::io::ErrorKind::BrokenPipe,
                "session notification flush was not consumed",
            )
        })
    }

    pub async fn failed(&self) -> std::io::Error {
        self.0.closed().await;
        std::io::Error::new(
            std::io::ErrorKind::BrokenPipe,
            "session notification receiver closed",
        )
    }
}

impl SessionUpdateStream {
    pub async fn recv(&mut self) -> Result<Option<SessionUpdate>, std::io::Error> {
        loop {
            match self.0.recv().await {
                Some(SessionPublication::Update(update)) => return Ok(Some(*update)),
                Some(SessionPublication::Flush(reply)) => {
                    let _ = reply.send(());
                }
                None => return Ok(None),
            }
        }
    }

    pub fn try_recv(&mut self) -> Result<SessionUpdate, std::io::Error> {
        loop {
            match self.0.try_recv() {
                Ok(SessionPublication::Update(update)) => return Ok(*update),
                Ok(SessionPublication::Flush(reply)) => {
                    let _ = reply.send(());
                }
                Err(error) => {
                    return Err({
                        std::io::Error::new(
                            match error {
                                tokio::sync::mpsc::error::TryRecvError::Empty => {
                                    std::io::ErrorKind::WouldBlock
                                }
                                tokio::sync::mpsc::error::TryRecvError::Disconnected => {
                                    std::io::ErrorKind::UnexpectedEof
                                }
                            },
                            "session notification queue has no available update",
                        )
                    });
                }
            }
        }
    }
}

pub async fn failed(sink: Option<&SessionUpdateSink>) -> std::io::Error {
    match sink {
        Some(sink) => sink.failed().await,
        None => std::future::pending().await,
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum ProjectionTarget {
    Root,
}

/// Apply one accepted record edit. A missing predecessor requests the owner's full projection.
pub(super) fn project_change(
    broker: &super::HarnessBroker,
    source: &crate::exchange::Exchange,
    change: crate::exchange::ExchangeChange,
    _target: ProjectionTarget,
) -> crate::error::Result<Option<crate::timeline::stream::TimelinePatch>> {
    use crate::exchange::{ExchangeChange, ToolEdit};
    let status = || -> crate::error::Result<_> {
        Ok((
            broker.live_interaction_status(Some(source))?,
            broker
                .observer
                .status_thoughts
                .load(std::sync::atomic::Ordering::Relaxed),
        ))
    };
    let presentation = || {
        broker
            .presentation
            .lock()
            .map_err(|_| crate::HarnessError::Poisoned("session presentation lock poisoned"))
    };
    match change {
        ExchangeChange::Unchanged => unreachable!("no-op handled by owner"),
        ExchangeChange::Started { resumed_steering } => {
            if resumed_steering {
                return Ok(None);
            }
            let (phase, thoughts) = status()?;
            presentation()?.start_exchange_turn(source, &phase, thoughts)
        }
        ExchangeChange::Metadata(edit) => presentation()?.update_turn_metadata(&source.id, &edit),
        ExchangeChange::Usage(usage) => presentation()?.update_exchange_usage(
            &source.id,
            source.turn.len(),
            source.metrics.observed_elapsed_ms,
            usage,
        ),
        ExchangeChange::Context(change) => presentation()?.update_exchange_context(&change),
        ExchangeChange::Compaction { position, context } => {
            let (phase, thoughts) = status()?;
            presentation()?.update_exchange_compaction_with_context(
                source,
                position,
                &phase,
                thoughts,
                context.as_ref(),
            )
        }
        ExchangeChange::Terminal(terminal) => {
            let (phase, thoughts) = status()?;
            presentation()?.update_terminal_turn(&source.id, &terminal, Some((&phase, thoughts)))
        }
        ExchangeChange::Read { turn, source_start } => {
            crate::error::ensure!(source.has_turn(&turn), "read lost its original turn");
            let (phase, thoughts) = status()?;
            presentation()?.append_activity_rows(source, source_start, Some((&phase, thoughts)))
        }
        ExchangeChange::AgentInteraction { source_start } => {
            let (phase, thoughts) = status()?;
            presentation()?.append_activity_rows(source, source_start, Some((&phase, thoughts)))
        }
        ExchangeChange::Message(message) => {
            if let Some(input) = message.input {
                let (phase, thoughts) = status()?;
                presentation()?.update_root_native_input(
                    source,
                    &message.update,
                    &input.edit,
                    &phase,
                    thoughts,
                )
            } else {
                presentation()?.update_message(source, &message.update)
            }
        }
        ExchangeChange::Tool(edit) => match edit {
            ToolEdit::Append(output) => presentation()?.append_tool_output(source, output),
            ToolEdit::Replace(output) => presentation()?.replace_live_tool_output(source, &output),
            ToolEdit::Lifecycle(update) => presentation()?.update_tool_lifecycle(source, &update),
            ToolEdit::Metadata(update) => presentation()?.update_tool_metadata(source, &update),
        },
    }
}

/// Publish session effects before content and the first consumption after it.
pub(super) fn publish_change(
    broker: &super::HarnessBroker,
    source: &crate::exchange::Exchange,
    mut change: crate::exchange::ExchangeChange,
    notification: Option<SessionUpdate>,
) -> crate::error::Result<super::AppliedProviderEvent> {
    use super::AppliedProviderEvent;
    use crate::exchange::ExchangeChange;
    if matches!(change, ExchangeChange::Unchanged) {
        return Ok(notification.map_or(AppliedProviderEvent::None, AppliedProviderEvent::Update));
    }
    let consumed = if let ExchangeChange::Message(message) = &mut change {
        message
            .input
            .as_mut()
            .and_then(|input| input.consumed.take())
    } else {
        None
    };
    let patch = match project_change(broker, source, change, ProjectionTarget::Root)? {
        Some(patch) => patch,
        None => broker.reconcile_committed_live_interaction(source)?,
    };
    let mut effects = Vec::new();
    if let Some(update) = notification {
        effects.push(AppliedProviderEvent::Update(update));
    }
    effects.push(AppliedProviderEvent::Timeline(patch));
    if let Some(prompt) = consumed {
        effects.push(AppliedProviderEvent::Update(SessionUpdate::Timeline {
            update: TimelineUpdate::Node {
                prompt: Some(Box::new(prompt)),
            },
        }));
    }
    Ok(AppliedProviderEvent::Effects(effects))
}
