use crate::session::provider::ThreadScope;
use serde::{Deserialize, Serialize};
use forge_protocol::message::SessionEvent;

use crate::session::provider::PermissionApprovalEvent;
use crate::session::provider::{HarnessEvent, ProviderEvent};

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
    /// Publish adapter-owned terminal inventory independently of foreground work.
    Terminals {
        inventory: forge_provider_api::terminal::TerminalInventory,
    },
    ExecutionState {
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

#[derive(Clone, Debug, Deserialize, Serialize)]
pub struct PlanProgressUpdate {
    pub execution_id: String,
    pub revision: u32,
    pub progress: forge_plan::SemanticProgress,
}

impl SessionUpdate {
    /// Identify display updates whose loss leaves execution and receipt ownership intact.
    pub(crate) fn is_observation(&self) -> bool {
        match self {
            Self::Agent { .. }
            | Self::Terminals { .. }
            | Self::ContextUsage { .. }
            | Self::TurnStatus { .. }
            | Self::TimelineNode { .. }
            | Self::CleanupProgress { .. }
            | Self::Diagnostic { .. } => true,
            Self::DocumentChanged(change) => !change.is_handoff(),
            Self::ChecksChanged
            | Self::ExecutionState { .. }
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
        use crate::session::provider::HostEvent;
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
                crate::session::provider::terminal_status::BackgroundTerminalStatus::from_inventory(
                    inventory.clone(),
                ),
            ),
            SessionUpdate::ExecutionState { snapshot } => notify(
                serializer,
                "execution_state",
                None,
                super::SessionChanged { snapshot },
            ),
            SessionUpdate::Approval {
                thread,
                approval_source,
                update,
            } => match update.as_ref() {
                PermissionApprovalEvent::Requested(request) => notify(
                    serializer,
                    "approval_requested",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
                PermissionApprovalEvent::Resolved(request) => notify(
                    serializer,
                    "approval_resolved",
                    None,
                    Approval {
                        thread,
                        approval_source: *approval_source,
                        request,
                    },
                ),
                PermissionApprovalEvent::Cancelled(request) => notify(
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
                message
                    .as_ref()
                    .map(forge_provider_api::SanitizedMessage::as_str),
                (),
            ),
            SessionUpdate::TimelineNode { prompt } => notify(
                serializer,
                "timeline_node_updated",
                None,
                TimelineNode {
                    node: PromptNode { prompt },
                },
            ),
            SessionUpdate::PlanProgress { progress } => {
                notify(serializer, "plan_execution_progress", None, progress)
            }
            SessionUpdate::DocumentChanged(change) => change.notification().serialize(serializer),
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
        SessionUpdate::DocumentChanged(change) => SessionEvent::new(
            session.to_owned(),
            SessionEventName::DocumentChanged,
            change.notification(),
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
            SessionEvent::new(session.to_owned(), SessionEventName::ProviderEvent, update)
        }
    }
}

impl super::Session {
    /// Capture state changes before releasing the session lock for delivery.
    pub(super) fn pending_updates(
        &mut self,
        updates: Vec<SessionUpdate>,
    ) -> crate::error::Result<PendingUpdates> {
        self.pending_updates_with_events(updates, Vec::new())
    }

    pub(super) fn pending_updates_with_events(
        &mut self,
        mut updates: Vec<SessionUpdate>,
        mut events: Vec<SessionEvent>,
    ) -> crate::error::Result<PendingUpdates> {
        self.accept_updates(&mut updates);
        if self.event_sink.is_none() {
            self.encode_updates(&updates, &mut events)?;
        }
        Ok(PendingUpdates {
            edits: self.take_edit_publication(),
            sink: self.event_sink.clone(),
            updates,
            events,
        })
    }

    /// The owner sends idle observations directly. Edit replay can finish after
    /// the foreground's update stream has closed.
    pub(super) fn observation_events(
        &mut self,
        mut updates: Vec<SessionUpdate>,
    ) -> crate::error::Result<Vec<SessionEvent>> {
        self.accept_updates(&mut updates);
        let mut events = Vec::with_capacity(updates.len());
        self.encode_updates(&updates, &mut events)?;
        if self.session_updates.is_some()
            && let Some(edits) = self.take_edit_publication()
        {
            let pending_updates = PendingUpdates {
                edits: Some(edits),
                sink: self.session_updates.clone(),
                updates: Vec::new(),
                events: Vec::new(),
            };
            tokio::spawn(async move {
                if let Err(error) = pending_updates.publish().await {
                    tracing::warn!(%error, "session edit update failed");
                }
            });
        }
        Ok(events)
    }

    fn accept_updates(&self, updates: &mut Vec<SessionUpdate>) {
        updates.retain(|update| !matches!(update,
            SessionUpdate::DocumentChanged(change) if change.is_empty()
        ));
        if updates.iter().any(SessionUpdate::wakes_input) {
            self.observer.input.changed.notify_one();
        }
    }

    fn encode_updates(
        &self,
        updates: &[SessionUpdate],
        events: &mut Vec<SessionEvent>,
    ) -> crate::error::Result<()> {
        for update in updates {
            events.push(encode_session_event(&self.info.id, update)?);
        }
        Ok(())
    }

    fn take_edit_publication(&mut self) -> Option<super::reported_edits::EditPublication> {
        self.reported_edits
            .as_mut()?
            .publication(&self.info.id, &self.observer.timeline)
    }
}

/// Own ordered session updates after the state lock is released.
pub(crate) struct PendingUpdates {
    edits: Option<super::reported_edits::EditPublication>,
    sink: Option<SessionUpdateSink>,
    pub(super) updates: Vec<SessionUpdate>,
    pub(super) events: Vec<SessionEvent>,
}

impl PendingUpdates {
    /// Coalesce adjacent document changes and keep the newest cumulative edit replay.
    pub(super) fn append_to(mut self, combined: &mut Option<Self>) {
        if self.edits.is_none() && self.updates.is_empty() && self.events.is_empty() {
            return;
        }
        let target = combined.get_or_insert_with(|| Self {
            edits: None,
            sink: None,
            updates: Vec::new(),
            events: Vec::new(),
        });
        if self.edits.is_some() {
            target.edits = self.edits;
        }
        if target.sink.is_none() {
            target.sink = self.sink;
        }
        for update in self.updates {
            push_coalesced_update(&mut target.updates, update);
        }
        target.events.append(&mut self.events);
    }

    /// Deliver queued updates in order and collect events for non-streaming callers.
    pub(crate) async fn publish(mut self) -> crate::error::Result<Vec<SessionEvent>> {
        if let Some(publication) = self.edits.take()
            && let Some(patch) = publication.publish().await?
            && !patch.is_empty()
        {
            let update = SessionUpdate::DocumentChanged(patch);
            if self.sink.is_none() {
                self.events.push(encode_session_event(
                    &publication.session_id,
                    &update,
                )?);
            }
            self.updates.push(update);
        }
        if let Some(sink) = self.sink {
            for update in self.updates {
                sink.send_wait(update).await?;
            }
        }
        Ok(self.events)
    }

    /// Transfer committed update facts to the session owner instead of a separate forwarder.
    /// Buffered fallback events are derived from these updates and must not be sent a second time.
    pub(crate) fn into_updates(self) -> Vec<SessionUpdate> {
        self.updates
    }

    /// Wait until the external forwarder has consumed every update in this batch.
    pub(crate) async fn publish_and_flush(self) -> crate::error::Result<Vec<SessionEvent>> {
        let sink = self.sink.clone();
        let events = self.publish().await?;
        if let Some(sink) = sink {
            sink.flush().await?;
        }
        Ok(events)
    }
}

fn push_coalesced_update(updates: &mut Vec<SessionUpdate>, update: SessionUpdate) {
    let SessionUpdate::DocumentChanged(change) = update else {
        updates.push(update);
        return;
    };
    if let Some(SessionUpdate::DocumentChanged(previous)) = updates.last_mut()
        && !previous.is_handoff()
    {
        previous.revision = previous.revision.max(change.revision);
        if change.status.is_some() {
            previous.status = change.status;
        }
        return;
    }
    updates.push(SessionUpdate::DocumentChanged(change));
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
