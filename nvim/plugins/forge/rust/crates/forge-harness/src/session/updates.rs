use crate::session::provider::ThreadScope;
use serde::{Deserialize, Serialize};
use forge_protocol::message::SessionEvent;

use crate::session::provider::PermissionApprovalEvent;
use crate::session::provider::{HarnessEvent, ProviderEvent};

/// Set the severity shown for a provider diagnostic.
#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum DiagnosticSeverity {
    Info,
    Warning,
    Error,
}
/// Describe a provider error and the thread or turn that reported it.
#[derive(Clone, Debug, Serialize)]
pub struct DiagnosticView {
    pub kind: forge_provider_api::ProviderErrorKind,
    pub message: forge_provider_api::SanitizedMessage,
    pub severity: DiagnosticSeverity,
    pub scope: crate::session::provider::EventScope,
    pub native_scope: forge_provider_api::WarningScope,
}
impl DiagnosticView {
    /// Present a typed failure at its original native address.
    pub fn failure(
        scope: crate::session::provider::EventScope,
        native_scope: forge_provider_api::WarningScope,
        failure: &forge_provider_api::ProviderOperationError,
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

#[derive(Debug)]
pub enum SessionUpdate {
    /// Invalidate check catalogs after a committed check update.
    ChecksChanged,
    /// Publish adapter-owned terminal inventory independently of provider work.
    Terminals {
        inventory: forge_provider_api::terminal::TerminalInventory,
    },
    SessionChanged {
        snapshot: Box<super::LiveSessionSnapshot>,
    },
    Approval {
        thread: crate::session::provider::ThreadIdentity,
        approval_source: crate::session::provider::ApprovalSource,
        update: Box<PermissionApprovalEvent>,
    },
    Agent {
        snapshot: super::AgentSnapshot,
    },
    Runtime {
        session_id: String,
        runtime: crate::session::provider::ProviderRuntimeInfo,
    },
    ContextUsage {
        usage: crate::session::ContextUsage,
    },
    /// Publish the committed snapshot after confirmed model-context replacement.
    ContextCompacted {
        snapshot: Box<super::LiveSessionSnapshot>,
    },
    TurnStarted {
        address: crate::session::provider::TurnAddress,
    },
    TurnStatus {
        message: Option<forge_provider_api::SanitizedMessage>,
    },
    TimelineNode {
        prompt: Option<Box<crate::session::ExchangeInput>>,
    },
    PlanProgress {
        progress: PlanProgressUpdate,
    },
    DocumentChanged(crate::session::timeline::TimelineChange),
    Configuration {
        snapshot: Box<super::LiveSessionSnapshot>,
        operation_id: Option<String>,
        catalog: Box<crate::session::provider::ProviderSessionSettings>,
    },
    /// Provider cleanup progress after a request ends.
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

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanProgressUpdate {
    pub execution_id: String,
    pub revision: u32,
    pub progress: forge_plan::SemanticProgress,
}

impl SessionUpdate {
    /// Translate provider events that also change what the editor shows.
    pub fn from_provider_event(event: &HarnessEvent) -> Option<Self> {
        use crate::session::provider::HostEvent;
        use forge_provider_api::{
            ProviderConnectionEvent, ProviderNoticeSeverity, ProviderWarningKind, ThreadEvent,
            TurnEvent,
        };
        match event {
            HarnessEvent::Native { scope, event, .. } => match event.as_ref() {
                ProviderEvent::Provider { event } => match event {
                    ProviderConnectionEvent::CapabilitiesChanged(_) => None,
                    ProviderConnectionEvent::Warning(warning) => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView {
                            kind: match warning.kind {
                                ProviderWarningKind::NativeNotice { category } => category,
                                _ => forge_provider_api::ProviderErrorKind::Unknown,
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
                            address: crate::session::provider::TurnAddress {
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
                    approval_source,
                    event,
                } => Some(Self::Approval {
                    thread: scope.thread(),
                    approval_source: *approval_source,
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

    pub(super) fn changes_input_readiness(&self) -> bool {
        matches!(self, Self::SessionChanged { .. } | Self::TurnStarted { .. })
    }
}

/// Serialize the client-facing envelope once, after selecting the update's concrete data.
#[derive(Serialize)]
struct EventText<'a, Data> {
    kind: &'static str,
    text: Option<&'a str>,
    data: Data,
}

#[derive(Serialize)]
struct Approval<'a, Request> {
    #[serde(rename = "execution_owner")]
    thread: &'a crate::session::provider::ThreadIdentity,
    #[serde(rename = "execution_kind")]
    approval_source: crate::session::provider::ApprovalSource,
    #[serde(flatten)]
    request: &'a Request,
}

#[derive(Serialize)]
struct ConfigurationApplied<'a> {
    snapshot: &'a super::LiveSessionSnapshot,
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
    prompt: &'a Option<Box<crate::session::ExchangeInput>>,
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
    kind: forge_provider_api::ProviderErrorKind,
    severity: DiagnosticSeverity,
    scope: &'a crate::session::provider::EventScope,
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
        fn write_event<S: serde::Serializer>(
            serializer: S,
            kind: &'static str,
            text: Option<&str>,
            data: impl Serialize,
        ) -> Result<S::Ok, S::Error> {
            EventText { kind, text, data }.serialize(serializer)
        }
        match self {
            SessionUpdate::ChecksChanged => {
                write_event(serializer, "checks_changed", None, ChecksChanged {})
            }
            SessionUpdate::Terminals { inventory } => write_event(
                serializer,
                "terminals_changed",
                None,
                crate::session::provider::terminal_status::BackgroundTerminalStatus::from_inventory(
                    inventory.clone(),
                ),
            ),
            SessionUpdate::SessionChanged { snapshot } => write_event(
                serializer,
                "execution_state",
                None,
                super::event::EventDetails::Session { snapshot },
            ),
            SessionUpdate::Approval {
                thread,
                approval_source,
                update,
            } => match update.as_ref() {
                PermissionApprovalEvent::Requested(request) => write_event(
                    serializer,
                    "approval_requested",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
                PermissionApprovalEvent::Resolved(request) => write_event(
                    serializer,
                    "approval_resolved",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
                PermissionApprovalEvent::Cancelled(request) => write_event(
                    serializer,
                    "approval_cancelled",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
            },
            SessionUpdate::Agent { snapshot } => {
                write_event(serializer, "agent_updated", None, snapshot)
            }
            SessionUpdate::Runtime {
                session_id,
                runtime,
            } => write_event(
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
                write_event(serializer, "context_usage", None, usage)
            }
            SessionUpdate::ContextCompacted { snapshot } => {
                write_event(serializer, "context_compacted", None, snapshot)
            }
            SessionUpdate::TurnStarted { address } => {
                write_event(serializer, "turn_started", None, address)
            }
            SessionUpdate::TurnStatus { message } => write_event(
                serializer,
                "turn_status",
                message
                    .as_ref()
                    .map(forge_provider_api::SanitizedMessage::as_str),
                (),
            ),
            SessionUpdate::TimelineNode { prompt } => write_event(
                serializer,
                "timeline_node_updated",
                None,
                TimelineNode {
                    node: PromptNode { prompt },
                },
            ),
            SessionUpdate::PlanProgress { progress } => {
                write_event(serializer, "plan_execution_progress", None, progress)
            }
            SessionUpdate::DocumentChanged(change) => change.serialize(serializer),
            SessionUpdate::Configuration {
                snapshot,
                operation_id,
                ..
            } => write_event(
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
                write_event(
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
            SessionUpdate::Diagnostic { diagnostic } => write_event(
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
            SessionUpdate::CheckFailure { run_id, error } => write_event(
                serializer,
                "checks_configuration_error",
                None,
                CheckFailure { run_id, error },
            ),
        }
    }
}

impl SessionUpdate {
    /// Encode the update directly as its editor event, preserving the wire event name.
    pub(crate) fn editor_event(&self, session: &str) -> Result<SessionEvent, serde_json::Error> {
        use forge_protocol::contract::SessionEventName;

        match self {
            SessionUpdate::ContextCompacted { snapshot } => SessionEvent::new(
                session.to_owned(),
                SessionEventName::ContextCompacted,
                snapshot,
            ),
            SessionUpdate::SessionChanged { snapshot } => SessionEvent::new(
                session.to_owned(),
                SessionEventName::SessionChanged,
                super::event::EventDetails::Session { snapshot },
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
            SessionUpdate::DocumentChanged(change) => SessionEvent::new(
                session.to_owned(),
                SessionEventName::DocumentChanged,
                change,
            ),
            SessionUpdate::ChecksChanged => SessionEvent::new(
                session.to_owned(),
                SessionEventName::ChecksChanged,
                ChecksChanged {},
            ),
            SessionUpdate::Terminals { .. }
            | SessionUpdate::Approval { .. }
            | SessionUpdate::Agent { .. }
            | SessionUpdate::Runtime { .. }
            | SessionUpdate::ContextUsage { .. }
            | SessionUpdate::TurnStarted { .. }
            | SessionUpdate::TurnStatus { .. }
            | SessionUpdate::TimelineNode { .. }
            | SessionUpdate::PlanProgress { .. }
            | SessionUpdate::CleanupProgress { .. }
            | SessionUpdate::Diagnostic { .. }
            | SessionUpdate::CheckFailure { .. } => {
                SessionEvent::new(session.to_owned(), SessionEventName::ProviderEvent, self)
            }
        }
    }
}

#[derive(Clone)]
pub struct SessionUpdateSink(tokio::sync::mpsc::Sender<UpdateMessage>);

pub struct SessionUpdateStream(tokio::sync::mpsc::Receiver<UpdateMessage>);

enum UpdateMessage {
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
            .send(UpdateMessage::Update(Box::new(update)))
            .await
            .map_err(|_| {
                std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "session update receiver closed",
                )
            })
    }

    /// Wait until the consumer has processed all preceding updates.
    pub async fn flush(&self) -> Result<(), std::io::Error> {
        let (reply, received) = tokio::sync::oneshot::channel();
        self.0
            .send(UpdateMessage::Flush(reply))
            .await
            .map_err(|_| {
                std::io::Error::new(
                    std::io::ErrorKind::BrokenPipe,
                    "session update receiver closed",
                )
            })?;
        received.await.map_err(|_| {
            std::io::Error::new(
                std::io::ErrorKind::BrokenPipe,
                "session update flush was not consumed",
            )
        })
    }

    pub async fn failed(&self) -> std::io::Error {
        self.0.closed().await;
        std::io::Error::new(
            std::io::ErrorKind::BrokenPipe,
            "session update receiver closed",
        )
    }
}

impl SessionUpdateStream {
    pub async fn recv(&mut self) -> Option<Box<SessionUpdate>> {
        loop {
            match self.0.recv().await? {
                UpdateMessage::Update(update) => return Some(update),
                UpdateMessage::Flush(reply) => {
                    let _ = reply.send(());
                }
            }
        }
    }

    pub(super) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }

    pub(super) fn try_recv(&mut self) -> Option<Box<SessionUpdate>> {
        loop {
            match self.0.try_recv().ok()? {
                UpdateMessage::Update(update) => return Some(update),
                UpdateMessage::Flush(reply) => {
                    let _ = reply.send(());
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
