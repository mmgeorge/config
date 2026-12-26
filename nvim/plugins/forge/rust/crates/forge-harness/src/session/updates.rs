use crate::session::provider::ThreadScope;
use forge_protocol::message::SessionEvent;
use serde::Serialize;

use crate::session::provider::PermissionApprovalEvent;
use crate::session::provider::{HarnessEvent, ProviderEvent};

/// Set the severity shown for a provider diagnostic.
#[derive(Clone, Copy, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum DiagnosticSeverity {
    Info,
    Warning,
    Error,
}
/// Describe a provider error and the thread or turn that reported it.
#[derive(Clone, Debug, Serialize)]
pub(crate) struct DiagnosticView {
    pub(crate) kind: forge_provider_api::ProviderErrorKind,
    pub(crate) message: forge_provider_api::SanitizedMessage,
    pub(crate) severity: DiagnosticSeverity,
    pub(crate) scope: crate::session::provider::EventScope,
}
impl DiagnosticView {
    /// Present a typed failure in the scope that reported it.
    pub(crate) fn failure(
        scope: crate::session::provider::EventScope,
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
        }
    }
}

/// Editor output kept typed until it is sent, so queued document changes merge without decoding.
#[derive(Clone, Debug)]
pub(crate) enum EditorUpdate {
    Document(crate::session::timeline::TimelineChange),
    /// A complete snapshot that replaces an earlier unsent one with the same key.
    Refresh {
        key: RefreshKey,
        revision: u64,
        event: SessionEvent,
    },
    Event(SessionEvent),
}

impl From<SessionEvent> for EditorUpdate {
    fn from(event: SessionEvent) -> Self {
        Self::Event(event)
    }
}

impl From<crate::session::timeline::TimelineChange> for EditorUpdate {
    fn from(change: crate::session::timeline::TimelineChange) -> Self {
        Self::Document(change)
    }
}

/// Snapshots that the editor reads whole, in the order they are sent.
#[derive(Clone, Copy, Debug, Eq, Ord, PartialEq, PartialOrd)]
pub(crate) enum RefreshKey {
    Questions,
    Agents,
    Terminals,
    ContextUsage,
    TurnStatus,
    Checks,
}

#[derive(Debug)]
pub(crate) enum SessionUpdate {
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
    /// The exchange and everything after it left the conversation.
    InteractionRolledBack {
        id: String,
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
        cleanup: PendingCleanup,
    },
    Diagnostic {
        diagnostic: DiagnosticView,
    },
    CheckFailure {
        run_id: String,
        error: String,
    },
}

/// Provider work that outlasts the command that ended it.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum PendingCleanup {
    Cancellation,
    Close,
}

impl PendingCleanup {
    const fn message(self) -> &'static str {
        match self {
            Self::Cancellation => "Cancellation still pending",
            Self::Close => "Cleanup still pending",
        }
    }
}

impl SessionUpdate {
    /// Translate provider events that also change what the editor shows.
    pub(crate) fn from_provider_event(event: &HarnessEvent) -> Option<Self> {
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
                        },
                    }),
                    ProviderConnectionEvent::Unavailable(unavailable) => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView {
                            kind: unavailable.failure.kind(),
                            message: unavailable.message.clone(),
                            severity: DiagnosticSeverity::Error,
                            scope: scope.clone(),
                        },
                    }),
                },
                ProviderEvent::Thread { event, .. } => match event {
                    ThreadEvent::Error { error, message } => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView::failure(
                            scope.clone(),
                            error,
                            message.as_deref(),
                        ),
                    }),
                    ThreadEvent::TerminalsUpdated(Ok(inventory)) => Some(Self::Terminals {
                        inventory: inventory.clone(),
                    }),
                    ThreadEvent::TerminalsUpdated(Err(error)) => Some(Self::Diagnostic {
                        diagnostic: DiagnosticView::failure(scope.clone(), error, None),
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
                    },
                }),
                HostEvent::DirectoryAccessGranted(_)
                | HostEvent::CapabilitiesNegotiated { .. }
                | HostEvent::RetryUpdated { .. } => None,
            },
        }
    }

    pub(super) fn changes_input_readiness(&self) -> bool {
        matches!(self, Self::SessionChanged { .. } | Self::TurnStarted { .. })
    }
}

/// The body of a `provider_event`, whose kind selects its fields.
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
}

#[derive(Serialize)]
struct CheckFailure<'a> {
    run_id: &'a str,
    error: &'a str,
}

#[derive(Serialize)]
struct InteractionRolledBack<'a> {
    id: &'a str,
}

#[derive(Serialize)]
struct ChecksChanged {}

impl SessionUpdate {
    /// Encode everything except a document change, which can still merge before it is sent.
    pub(crate) fn editor_update(&self, session: &str) -> Result<EditorUpdate, serde_json::Error> {
        use forge_protocol::contract::SessionEventName;

        let event = match self {
            Self::ContextCompacted { snapshot } => SessionEvent::new(
                session.to_owned(),
                SessionEventName::ContextCompacted,
                snapshot,
            ),
            Self::SessionChanged { snapshot } => SessionEvent::new(
                session.to_owned(),
                SessionEventName::SessionChanged,
                super::event::EventDetails::Session { snapshot },
            ),
            Self::Configuration {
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
            Self::InteractionRolledBack { id } => SessionEvent::new(
                session.to_owned(),
                SessionEventName::InteractionRolledBack,
                InteractionRolledBack { id },
            ),
            Self::DocumentChanged(change) => return Ok(EditorUpdate::Document(change.clone())),
            Self::ChecksChanged => SessionEvent::new(
                session.to_owned(),
                SessionEventName::ChecksChanged,
                ChecksChanged {},
            ),
            Self::Terminals { inventory } => provider_event(
                session,
                "terminals_changed",
                None,
                crate::session::provider::terminal_status::BackgroundTerminalStatus::from_inventory(
                    inventory.clone(),
                ),
            ),
            Self::Approval {
                thread,
                approval_source,
                update,
            } => match update.as_ref() {
                PermissionApprovalEvent::Requested(request) => provider_event(
                    session,
                    "approval_requested",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
                PermissionApprovalEvent::Resolved(request) => provider_event(
                    session,
                    "approval_resolved",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
                PermissionApprovalEvent::Cancelled(request) => provider_event(
                    session,
                    "approval_cancelled",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
            },
            Self::Agent { snapshot } => provider_event(session, "agent_updated", None, snapshot),
            Self::Runtime {
                session_id,
                runtime,
            } => SessionEvent::new(
                session.to_owned(),
                SessionEventName::ProviderEvent,
                runtime_resolved(session_id, runtime),
            ),
            Self::ContextUsage { usage } => provider_event(session, "context_usage", None, usage),
            Self::TurnStarted { address } => provider_event(session, "turn_started", None, address),
            Self::TurnStatus { message } => provider_event(
                session,
                "turn_status",
                message
                    .as_ref()
                    .map(forge_provider_api::SanitizedMessage::as_str),
                (),
            ),
            Self::CleanupProgress {
                operation_id,
                cleanup,
            } => {
                let message = cleanup.message();
                provider_event(
                    session,
                    "cleanup_progress",
                    Some(message),
                    CleanupNotice {
                        operation_id,
                        policy: match cleanup {
                            PendingCleanup::Cancellation => "cancellation",
                            PendingCleanup::Close => "close",
                        },
                        state: "pending",
                        message,
                    },
                )
            }
            Self::Diagnostic { diagnostic } => provider_event(
                session,
                "error",
                Some(&diagnostic.message.to_string()),
                DiagnosticDetails {
                    kind: diagnostic.kind,
                    severity: diagnostic.severity,
                    scope: &diagnostic.scope,
                },
            ),
            Self::CheckFailure { run_id, error } => provider_event(
                session,
                "checks_configuration_error",
                None,
                CheckFailure { run_id, error },
            ),
        }?;
        Ok(match self.refresh_key() {
            Some((key, revision)) => EditorUpdate::Refresh {
                key,
                revision,
                event,
            },
            None => EditorUpdate::Event(event),
        })
    }

    fn refresh_key(&self) -> Option<(RefreshKey, u64)> {
        match self {
            // One root snapshot carries every agent and its current revision.
            Self::Agent { snapshot } => Some((RefreshKey::Agents, snapshot.revision)),
            Self::Terminals { .. } => Some((RefreshKey::Terminals, 0)),
            Self::ContextUsage { .. } => Some((RefreshKey::ContextUsage, 0)),
            Self::TurnStatus { .. } => Some((RefreshKey::TurnStatus, 0)),
            Self::ChecksChanged => Some((RefreshKey::Checks, 0)),
            _ => None,
        }
    }
}

/// Describe the provider and model that a turn runs with.
pub(crate) fn runtime_resolved<'a>(
    session_id: &'a str,
    runtime: &'a crate::session::provider::ProviderRuntimeInfo,
) -> impl Serialize + 'a {
    EventText {
        kind: "runtime_resolved",
        text: None,
        data: ResolvedRuntime {
            session_id,
            provider: &runtime.provider,
            model: &runtime.model,
        },
    }
}

fn provider_event(
    session: &str,
    kind: &'static str,
    text: Option<&str>,
    data: impl Serialize,
) -> Result<SessionEvent, serde_json::Error> {
    SessionEvent::new(
        session.to_owned(),
        forge_protocol::contract::SessionEventName::ProviderEvent,
        EventText { kind, text, data },
    )
}

#[derive(Clone)]
pub(crate) struct SessionUpdateSink(tokio::sync::mpsc::Sender<UpdateMessage>);

pub(crate) struct SessionUpdateStream(tokio::sync::mpsc::Receiver<UpdateMessage>);

enum UpdateMessage {
    Update(Box<SessionUpdate>),
    Flush(tokio::sync::oneshot::Sender<()>),
}

pub(crate) fn channel() -> (SessionUpdateSink, SessionUpdateStream) {
    let (sender, receiver) = tokio::sync::mpsc::channel(32);
    (SessionUpdateSink(sender), SessionUpdateStream(receiver))
}

impl SessionUpdateSink {
    pub(crate) async fn send_wait(&self, update: SessionUpdate) -> Result<(), std::io::Error> {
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
    pub(crate) async fn flush(&self) -> Result<(), std::io::Error> {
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

    pub(crate) async fn failed(&self) -> std::io::Error {
        self.0.closed().await;
        std::io::Error::new(
            std::io::ErrorKind::BrokenPipe,
            "session update receiver closed",
        )
    }
}

impl SessionUpdateStream {
    pub(crate) async fn recv(&mut self) -> Option<Box<SessionUpdate>> {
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

pub(crate) async fn failed(sink: Option<&SessionUpdateSink>) -> std::io::Error {
    match sink {
        Some(sink) => sink.failed().await,
        None => std::future::pending().await,
    }
}
