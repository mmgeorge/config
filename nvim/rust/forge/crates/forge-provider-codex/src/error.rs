use crate::transport::connection::CodexConnectionError;
use forge_provider_api::error::{ProviderFailureKind, ProviderOperation};
use forge_provider_api::{ProviderError, ProviderFailure};

/// Preserve typed causes while retaining operation context inside the Codex adapter.
#[derive(Debug, thiserror::Error)]
pub(crate) enum CodexError {
    #[error(transparent)]
    Provider(#[from] ProviderError),
    #[error(transparent)]
    Connection(#[from] CodexConnectionError),
    #[error(transparent)]
    Io(#[from] std::io::Error),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error("collect Codex diagnostic reader: {0}")]
    DiagnosticReader(#[source] tokio::task::JoinError),
    #[error("terminate shared Codex app-server: {0}")]
    TerminateServer(#[source] std::io::Error),
    #[error("collect shared Codex app-server: {0}")]
    CollectServer(#[source] std::io::Error),
    #[error("shared Codex runtime is shut down")]
    RuntimeClosed,
    #[error("shared Codex app-server did not retain its endpoint")]
    MissingEndpoint,
    #[error("collect Codex app-server during startup: {0}")]
    StartupCollection(#[source] std::io::Error),
    #[error("shared Codex app-server exited during startup with {status}: {error}\n{diagnostics}")]
    StartupExit {
        status: std::process::ExitStatus,
        #[source]
        error: CodexConnectionError,
        diagnostics: String,
    },
    #[error("reserve a loopback port for the shared Codex app-server: {0}")]
    ReservePort(#[source] std::io::Error),
    #[error("Codex provider launch command is empty")]
    EmptyCommand,
    #[error("Codex protocol invariant failed: {0}")]
    ProtocolInvariant(&'static str),
    #[error("owned Codex app-server has no native child")]
    MissingChild,
    #[error("owned Codex app-server has no stderr pipe")]
    MissingStderr,
    #[error("invalid Codex approval request: {0}")]
    ApprovalRequest(#[source] serde_json::Error),
    #[error("file proposal omitted its structured changes: {0}")]
    ProposalChanges(#[source] serde_json::Error),
    #[error("file proposal changed or retired while approval was pending")]
    ProposalChanged,
    #[error("file proposal has no affected paths")]
    EmptyProposal,
    #[error("file change omitted path")]
    MissingPath,
    #[error("file change has invalid move destination")]
    InvalidMovePath,
    #[error("file proposal target decoding failed: {0}")]
    ProposalTargets(String),
    #[error(transparent)]
    CommandAnalysis(#[from] forge_provider_api::permissions::CommandAnalysisError),
    #[error("Codex command approval input is malformed: {classification}")]
    CommandInput {
        classification: forge_provider_api::permissions::CommandAnalysisError,
        #[source]
        source: serde_json::Error,
    },
    #[error(transparent)]
    PermissionInput(#[from] forge_provider_runtime::permission_input::PermissionInputError),
}

/// Normalize a Codex transport failure at its requested operation boundary.
///
/// A connection this side released is the expected end of every binding's reader; its waiters
/// still fail.
pub(crate) fn codex(error: CodexConnectionError, operation: ProviderOperation) -> ProviderError {
    if matches!(&error, CodexConnectionError::Overflow) {
        return ProviderError::Observation(
            forge_provider_api::lifecycle::ObservationFailure::Overflow.with_cause(
                "Codex native event queue overflowed",
                error,
            ),
        );
    }
    let kind = match &error {
        CodexConnectionError::Overflow => unreachable!("overflow returned above"),
        CodexConnectionError::Encoding(_) => ProviderFailureKind::Protocol,
        CodexConnectionError::Transport { .. }
        | CodexConnectionError::Closed(_)
        | CodexConnectionError::Released => ProviderFailureKind::Transport,
    };
    ProviderError::from(ProviderFailure::new(operation, kind).at_phase(
        forge_provider_api::ProviderPhase::Observation,
        forge_provider_api::FailureDisposition::Uncertain,
    ))
    .with_source(error)
}

/// Preserve launch and cancellation evidence when normalizing connection failures.
pub(crate) fn connection_failure(operation: ProviderOperation, error: CodexError) -> ProviderError {
    match error {
        CodexError::Provider(error) => error.for_operation(operation),
        CodexError::Connection(error) => codex(error, operation),
        error => failure(operation, ProviderFailureKind::Transport).with_source(error),
    }
}

/// Describe owned app-server collection failures without exposing paths or native payloads.
pub(crate) fn shutdown_runtime_failure(
    error: CodexError,
    operation: ProviderOperation,
    kind: ProviderFailureKind,
) -> ProviderError {
    let reason = match &error {
        CodexError::TerminateServer(source) => {
            format!("terminate the owned Codex app-server: {}", source.kind())
        }
        CodexError::CollectServer(source) => {
            format!("collect the owned Codex app-server: {}", source.kind())
        }
        CodexError::DiagnosticReader(source) if source.is_panic() => {
            "the Codex diagnostic reader panicked during collection".into()
        }
        CodexError::DiagnosticReader(_) => "the Codex diagnostic reader could not be joined".into(),
        _ => "collect the owned Codex runtime".into(),
    };
    ProviderError::from_failure(
        ProviderFailure::new(operation, kind)
            .at_phase(
                forge_provider_api::ProviderPhase::Close,
                forge_provider_api::FailureDisposition::Invalidated,
            ),
        Some(reason),
    )
    .with_source(error)
}

pub(crate) fn combine_errors(mut errors: Vec<ProviderError>) -> Result<(), ProviderError> {
    if errors.is_empty() {
        return Ok(());
    }
    let primary = errors.remove(0);
    if errors.is_empty() {
        Err(primary)
    } else {
        Err(ProviderError::Combined {
            primary: Box::new(primary),
            secondary: errors,
        })
    }
}

pub(crate) fn combine_primary(primary: ProviderError, secondary: ProviderError) -> ProviderError {
    ProviderError::Combined {
        primary: Box::new(primary),
        secondary: vec![secondary],
    }
}

/// Classify a local failure using the operation’s established effects.
pub(crate) fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> ProviderError {
    use forge_provider_api::error::{FailureDisposition as Disposition, ProviderPhase as Phase};
    let (phase, disposition) = match (operation, kind) {
        (
            _,
            ProviderFailureKind::Rejected
            | ProviderFailureKind::ExecutionActive
            | ProviderFailureKind::WrongInvocation
            | ProviderFailureKind::SessionMissing
            | ProviderFailureKind::Policy
            | ProviderFailureKind::HistoryConflict
            | ProviderFailureKind::ResourceConflict,
        ) => (Phase::Admission, Disposition::Unchanged),
        (_, ProviderFailureKind::BindingClosed) => (Phase::Admission, Disposition::Closed),
        (ProviderOperation::ThreadClose | ProviderOperation::Shutdown, _) => {
            (Phase::Close, Disposition::Invalidated)
        }
        (ProviderOperation::TurnInterrupt, _) => (Phase::Interruption, Disposition::Uncertain),
        (ProviderOperation::ThreadConfigure, _) => (Phase::Preparation, Disposition::Invalidated),
        (ProviderOperation::ThreadCompact, _) => (Phase::Observation, Disposition::Invalidated),
        (ProviderOperation::UsageRead, _) => (Phase::Observation, Disposition::Unchanged),
        (
            ProviderOperation::InputRetract
            | ProviderOperation::ThreadFork
            | ProviderOperation::ThreadRewind,
            _,
        ) => (Phase::Observation, Disposition::Uncertain),
        (
            ProviderOperation::ThreadOpen
            | ProviderOperation::Inspect
            | ProviderOperation::ModelList
            | ProviderOperation::SkillList
            | ProviderOperation::McpList
            | ProviderOperation::GetTodos
            | ProviderOperation::TerminalList
            | ProviderOperation::TerminalTerminate
            | ProviderOperation::TurnStart
            | ProviderOperation::TurnSteer,
            _,
        ) => (Phase::Observation, Disposition::Uncertain),
    };
    ProviderFailure::new(operation, kind)
        .at_phase(phase, disposition)
        .into()
}
