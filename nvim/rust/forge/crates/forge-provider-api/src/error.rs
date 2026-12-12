use crate::{events, retry};

/// Identify the normalized operation whose provider boundary failed.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProviderOperation {
    /// Open a fresh live generation atomically with its event reader.
    ThreadOpen,
    /// Apply complete settled session defaults.
    ThreadConfigure,
    /// Create separate history at a stable boundary.
    ThreadFork,
    /// Compact settled native history.
    ThreadCompact,
    /// Discard settled native history after a retained checkpoint.
    ThreadRewind,
    /// Revoke and collect an entire binding.
    ThreadClose,
    /// Interrupt and settle one exact invocation.
    TurnInterrupt,
    /// Admit a journaled input into idle execution.
    TurnStart,
    /// Deliver input into an exact active invocation.
    TurnSteer,
    /// Observe stored native delivery evidence.
    /// Retract an explicitly authorized exact cancelled input.
    InputRetract,
    /// Read provider catalogs, versions, or baseline support without mutation.
    Inspect,
    /// Read subscription quota and session usage for an open binding.
    UsageRead,
    /// Collect all provider-owned work and shared runtimes.
    Shutdown,
    /// Read normalized opaque model choices.
    ModelList,
    /// Read native skill definitions and state.
    SkillList,
    /// Read configured or observed MCP state.
    McpList,
    /// Read todos from one existing binding.
    GetTodos,
    /// Read shells owned by one exact binding.
    TerminalList,
    /// Stop one shell without interrupting unrelated execution.
    TerminalTerminate,
}

/// Classify a provider failure without carrying its native code, payload, or message.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProviderFailureKind {
    /// The host explicitly cancelled the addressed operation.
    Cancelled,
    /// A retained operation identity was reused with a different immutable context or request.
    OperationConflict,
    /// The sole owned open result was already transferred to its original consumer.
    OperationResultTaken,
    /// Required credentials are absent, invalid, or no longer authenticated.
    Authentication,
    /// The requested action is outside the admitted authority.
    Authorization,
    /// Native context capacity prevents the requested operation.
    ContextLimit,
    /// Runtime or session preparation could not be established.
    Initialization,
    /// The requested normalized policy cannot be enforced.
    Policy,
    /// Native evidence violated the adapter protocol or normalized contract.
    Protocol,
    /// The provider account exhausted a reported usage allowance.
    Quota,
    /// The provider temporarily limited the request rate.
    RateLimited,
    /// The provider positively rejected the operation; effect disposition remains explicit.
    Rejected,
    /// The native runtime failed outside a more specific normalized category.
    Runtime,
    /// The exact requested history or binding cannot be found.
    SessionMissing,
    /// The native communication channel failed.
    Transport,
    /// A bounded wait elapsed; this category alone does not prove non-consumption.
    Timeout,
    /// The adapter cannot classify the native cause more precisely.
    Unknown,
    /// Required journal or receipt persistence failed.
    Persistence,
    /// The addressed binding is permanently closed.
    BindingClosed,
    /// The binding lost authority after an unrecoverable partial mutation or observation failure.
    BindingInvalidated,
    /// Settled history is required but execution remains active.
    ExecutionActive,
    /// Native terminal evidence is required before collection or history mutation.
    ExecutionNotTerminal,
    /// The target invocation does not own the addressed native work.
    WrongInvocation,
    /// An exact history position no longer matches the requested mutation.
    HistoryConflict,
    /// Surviving resources prevent safe configuration replacement.
    ResourceConflict,
}

/// Classify a failed executable launch without exposing native operating-system diagnostics.
#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
pub enum RuntimeLaunchFailure {
    /// The configured executable or its required interpreter could not be found.
    #[error("executable not found")]
    NotFound,
    /// The operating system refused permission to execute the configured program.
    #[error("permission denied")]
    PermissionDenied,
    /// Another operating-system failure prevented process creation.
    #[error("process creation failed; see Forge JSONL logs for details")]
    Unavailable,
}

/// Identify a lifecycle subphase independently of the requested operation.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum ProviderPhase {
    /// Validate identity and authority before native mutation.
    Admission,
    /// Prepare or replace private transport resources.
    Preparation,
    /// Hand work to the native transport.
    Dispatch,
    /// Observe native acknowledgement and lifecycle evidence.
    Observation,
    /// Request native interruption.
    Interruption,
    /// Join foreground workers and callbacks.
    Collection,
    /// Persist required delivery evidence.
    Persistence,
    /// Release an entire binding or shared runtime.
    Close,
}

/// Preserve what a failed operation proves about binding authority and native effects.
/// The failure category alone never establishes replay eligibility. Use this disposition
/// together with exact delivery/history evidence; Uncertain and Invalidated forbid blind replay.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
#[serde(rename_all = "snake_case")]
pub enum FailureDisposition {
    /// Native mutation did not occur and the binding remains usable.
    Unchanged,
    /// Native delivery or mutation may have occurred; automatic replay is forbidden.
    Uncertain,
    /// Callback authority is revoked and collection ownership remains retained.
    Invalidated,
    /// Required collection succeeded and the addressed binding is closed.
    Closed,
}

/// Own a safe normalized cause, actual requested operation, lifecycle phase, and effect disposition.
/// This value excludes native payloads and retains only normalized diagnostic fields.
/// Reattributing an operation must preserve
/// the cause, phase, and effects; independent cleanup causes retain their own operation tags.
#[derive(Clone, Copy, Debug, Eq, PartialEq, serde::Deserialize, serde::Serialize)]
pub struct ProviderFailure {
    operation: ProviderOperation,
    kind: ProviderFailureKind,
    phase: ProviderPhase,
    disposition: FailureDisposition,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    terminal_inventory_error: Option<crate::terminal::TerminalInventoryError>,
}

impl ProviderFailure {
    /// Create a rejection before native effects, with Admission/Unchanged evidence.
    /// Classify every later failure with at_phase; this constructor never proves that a
    /// request already handed to native transport was not consumed.
    pub const fn new(operation: ProviderOperation, kind: ProviderFailureKind) -> Self {
        Self {
            operation,
            kind,
            phase: ProviderPhase::Admission,
            disposition: FailureDisposition::Unchanged,
            terminal_inventory_error: None,
        }
    }

    /// Classify malformed terminal evidence while retaining only its normalized field failure.
    pub const fn terminal_inventory(
        operation: ProviderOperation,
        error: crate::terminal::TerminalInventoryError,
    ) -> Self {
        Self {
            terminal_inventory_error: Some(error),
            ..Self::new(operation, ProviderFailureKind::Protocol)
        }
    }

    /// Classify the failed phase and retained binding authority explicitly.
    pub const fn at_phase(mut self, phase: ProviderPhase, disposition: FailureDisposition) -> Self {
        self.phase = phase;
        self.disposition = disposition;
        self
    }
    /// Attribute a normalized cause to the public operation without changing its phase or effects.
    pub const fn for_operation(mut self, operation: ProviderOperation) -> Self {
        self.operation = operation;
        self
    }

    /// Get the lifecycle phase which failed.
    pub const fn phase(self) -> ProviderPhase {
        self.phase
    }
    /// Get the usable or invalidated binding disposition after failure.
    pub const fn disposition(self) -> FailureDisposition {
        self.disposition
    }

    /// Get the failed normalized provider operation.
    pub const fn operation(self) -> ProviderOperation {
        self.operation
    }

    /// Get the normalized failure category.
    pub const fn kind(self) -> ProviderFailureKind {
        self.kind
    }

    /// Get the normalized terminal field failure, without any native field value.
    pub const fn terminal_inventory_error(self) -> Option<crate::terminal::TerminalInventoryError> {
        self.terminal_inventory_error
    }
}

impl std::fmt::Display for ProviderFailure {
    /// Render a normalized failure classification for diagnostics.
    ///
    /// Forge has no sign-in flow of its own, so an authentication failure names the remedy:
    /// the user signs in through the provider's own CLI.
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.kind == ProviderFailureKind::Authentication {
            return write!(
                formatter,
                "provider {:?} failed: the provider CLI is not signed in. Sign in with that CLI (for example, run `claude` and log in for Claude Code), then retry",
                self.operation
            );
        }
        // Opening a thread whose retained history the adapter cannot resume safely, because a
        // repair would discard completed work or another owner holds it, fails on every attempt;
        // only a new session continues the work.
        if self.kind == ProviderFailureKind::HistoryConflict
            && self.operation == ProviderOperation::ThreadOpen
        {
            return write!(
                formatter,
                "provider {:?} failed: the provider's saved conversation for this session cannot be resumed without losing completed work or is held by another session. Continue in a new session with /new",
                self.operation
            );
        }
        write!(
            formatter,
            "provider {:?} failed: {:?}",
            self.operation, self.kind
        )?;
        if let Some(error) = self.terminal_inventory_error {
            write!(formatter, ": {error}")?;
        }
        Ok(())
    }
}

impl std::error::Error for ProviderFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.terminal_inventory_error
            .as_ref()
            .map(|error| error as &(dyn std::error::Error + 'static))
    }
}

/// Identify user cancellation across broker and task-coordinator error boundaries.
#[derive(Debug)]
pub struct TurnCancelled;

impl std::fmt::Display for TurnCancelled {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("Turn cancelled by user")
    }
}

impl std::error::Error for TurnCancelled {}

/// Preserve a failed cleanup phase without flattening its typed failure category.
#[derive(Clone, Debug)]
pub enum CleanupFailure {
    /// A bounded cleanup wait ended without proving collection completed.
    TimedOut,
    /// The attempted cleanup phase produced an independently typed cause.
    Failed(Box<ProviderError>),
}

impl std::fmt::Display for CleanupFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::TimedOut => formatter.write_str("provider cleanup timed out"),
            Self::Failed(error) => std::fmt::Display::fmt(error, formatter),
        }
    }
}

impl std::error::Error for CleanupFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::TimedOut => None,
            Self::Failed(error) => Some(error.as_ref()),
        }
    }
}

/// Record observation loss together with the result of each required cleanup phase.
#[derive(Clone, Debug)]
pub struct ObservationCleanup {
    observation: crate::lifecycle::ObservationFailure,
    origin: Option<Box<ProviderError>>,
    fencing: Vec<CleanupFailure>,
    cancellation: Vec<CleanupFailure>,
    collection: Vec<CleanupFailure>,
}

impl ObservationCleanup {
    /// Create a report after fencing, cancellation, and collection complete.
    pub fn new(
        observation: crate::lifecycle::ObservationFailure,
        fencing: Option<CleanupFailure>,
        cancellation: Option<CleanupFailure>,
        collection: Option<CleanupFailure>,
    ) -> Self {
        Self {
            observation,
            origin: None,
            fencing: fencing.into_iter().collect(),
            cancellation: cancellation.into_iter().collect(),
            collection: collection.into_iter().collect(),
        }
    }

    /// Retain the first typed failure that triggered cleanup.
    pub fn with_origin(mut self, origin: ProviderError) -> Self {
        self.origin.get_or_insert_with(|| Box::new(origin));
        self
    }

    /// Preserve source observation loss discovered during intentional collection.
    pub fn with_observation(mut self, observation: crate::lifecycle::ObservationFailure) -> Self {
        self.observation = observation;
        self
    }

    /// Get the typed failure that triggered cleanup, when known.
    pub fn origin(&self) -> Option<&ProviderError> {
        self.origin.as_deref()
    }
    /// Get the normalized observation failure.
    pub fn observation(&self) -> &crate::lifecycle::ObservationFailure {
        &self.observation
    }
    /// Get every callback-fencing failure in observation order.
    pub fn fencing(&self) -> &[CleanupFailure] {
        &self.fencing
    }
    /// Get every native cancellation failure in observation order.
    pub fn cancellation(&self) -> &[CleanupFailure] {
        &self.cancellation
    }
    /// Get every native collection failure in observation order.
    pub fn collection(&self) -> &[CleanupFailure] {
        &self.collection
    }
    /// Append an independently observed collection failure without wrapping this report.
    pub fn record_collection_failure(&mut self, failure: CleanupFailure) {
        self.collection.push(failure);
    }
    /// Report whether every required cleanup phase succeeded.
    pub fn collected(&self) -> bool {
        self.fencing.is_empty() && self.cancellation.is_empty() && self.collection.is_empty()
    }
}

impl std::fmt::Display for ObservationCleanup {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            formatter,
            "provider observation failed: {}",
            self.observation
        )?;
        if let Some(origin) = &self.origin {
            write!(formatter, "; origin: {origin}")?;
        }
        for (phase, errors) in [
            ("fencing", &self.fencing),
            ("cancellation", &self.cancellation),
            ("collection", &self.collection),
        ] {
            for error in errors {
                write!(formatter, "; {phase}: {error}")?;
            }
        }
        Ok(())
    }
}

impl std::error::Error for ObservationCleanup {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.origin
            .as_deref()
            .map(|error| error as &(dyn std::error::Error + 'static))
            .or(Some(&self.observation))
    }
}

/// Own normalized failure evidence across return and event boundaries.
/// Combined and preparation wrappers preserve independently failed cleanup phases. Neither
/// rendering nor operation reattribution may turn uncertain delivery into rejection or flatten
/// a scoped native cleanup failure into an unstructured string.
#[derive(Clone, Debug)]
pub enum ProviderError {
    /// A normalized identity, coverage, or lifecycle invariant was rejected.
    Contract(crate::lifecycle::LifecycleError),
    /// The actual requested operation failed with a typed cause, phase, and disposition.
    Failure {
        /// Normalized evidence for lifecycle and recovery decisions.
        failure: ProviderFailure,
        /// Optional explanation for display, preserved verbatim when nonblank.
        message: Option<String>,
    },
    /// The requested operation failed together with independently scoped cleanup work.
    Combined {
        /// Original requested-operation cause.
        primary: Box<ProviderError>,
        /// Independent additional causes in observation order; operation tags remain unchanged.
        secondary: Vec<ProviderError>,
    },
    /// Observation failed and each attempted cleanup phase has a retained typed report.
    Cleanup(std::sync::Arc<ObservationCleanup>),
    /// An optional operation or mode was rejected before native mutation.
    Unsupported(crate::capability::UnsupportedCapability),
    /// Reliable native observation ended without proving terminal completion.
    Observation(crate::lifecycle::ObservationFailure),
    /// The selected runtime does not satisfy the adapter version contract.
    RuntimeVersion(crate::version::RuntimeVersionError),
    /// The selected executable could not be launched; native details remain in diagnostic logs.
    RuntimeLaunch {
        /// Provider selected by the caller, independent of the failing catalog or session operation.
        provider: crate::ProviderId,
        /// Configured executable, without command arguments.
        runtime: std::path::PathBuf,
        /// Normalized operating-system launch failure.
        failure: RuntimeLaunchFailure,
    },
    /// Native preparation failed before its requested execution could be admitted.
    PreparationFailed(Box<ProviderError>),
    /// Preparation failed and required preparation cleanup failed independently.
    PreparationCleanup {
        /// Preparation cause attributed to the requested operation.
        cause: Box<ProviderError>,
        /// Independent cleanup cause whose own operation, phase, and disposition remain intact.
        cleanup: Box<ProviderError>,
    },
    /// Positive final evidence proves this attempt was not consumed; only the host may retry.
    NotConsumed,
    /// Dispatch may have occurred, but acceptance was not established.
    MutationUnconfirmed,
    /// Host cancellation was observed; independent cleanup failure must remain separate.
    Cancelled,
    /// Native execution ended interrupted without establishing a host cancellation request.
    Interrupted,
    /// Native terminal failure carries normalized evidence for host-owned retry policy.
    Retryable(Box<retry::RetryableFailure>),
    /// Normalized event delivery failed and its typed transport/observation cause is retained.
    Delivery(events::EventDeliveryError),
}

impl ProviderError {
    /// Create an admission failure with unchanged effects and no explanation.
    pub fn failure(operation: ProviderOperation, kind: ProviderFailureKind) -> Self {
        ProviderFailure::new(operation, kind).into()
    }

    /// Preserve the supplied explanation verbatim unless it consists entirely of whitespace.
    pub fn from_failure(failure: ProviderFailure, message: Option<String>) -> Self {
        Self::Failure {
            failure,
            message: message.filter(|text| !text.trim().is_empty()),
        }
    }

    /// Follow the requested operation through combined and preparation errors.
    /// Stop at cleanup reports so callers can classify observation loss independently.
    pub fn primary_cause(&self) -> &Self {
        match self {
            Self::Combined { primary, .. } => primary.primary_cause(),
            Self::PreparationFailed(cause) | Self::PreparationCleanup { cause, .. } => {
                cause.primary_cause()
            }
            Self::Contract(_)
            | Self::Failure { .. }
            | Self::Cleanup(_)
            | Self::Unsupported(_)
            | Self::Observation(_)
            | Self::RuntimeVersion(_)
            | Self::RuntimeLaunch { .. }
            | Self::NotConsumed
            | Self::MutationUnconfirmed
            | Self::Cancelled
            | Self::Interrupted
            | Self::Retryable(_)
            | Self::Delivery(_) => self,
        }
    }

    /// Borrow normalized facts from the primary cause, following any recorded cleanup origin.
    /// Specialized outcomes such as retry authorization have no bare failure here.
    pub fn primary_failure(&self) -> Option<&ProviderFailure> {
        let Self::Failure { failure, .. } = self.primary_diagnostic() else {
            return None;
        };
        Some(failure)
    }

    /// Borrow the primary explanation, including a retryable turn's retained message.
    /// Independent cleanup failures never supply a missing message.
    pub fn message(&self) -> Option<&str> {
        match self.primary_diagnostic() {
            Self::Failure { message, .. } => {
                message.as_deref().filter(|text| !text.trim().is_empty())
            }
            Self::Retryable(error) => error.result().failure_message(),
            Self::Contract(_)
            | Self::Combined { .. }
            | Self::Cleanup(_)
            | Self::Unsupported(_)
            | Self::Observation(_)
            | Self::RuntimeVersion(_)
            | Self::RuntimeLaunch { .. }
            | Self::PreparationFailed(_)
            | Self::PreparationCleanup { .. }
            | Self::NotConsumed
            | Self::MutationUnconfirmed
            | Self::Cancelled
            | Self::Interrupted
            | Self::Delivery(_) => None,
        }
    }

    /// Attribute the primary normalized cause to the operation actually requested.
    /// Preserve independent cleanup causes and all non-normalized typed evidence unchanged.
    pub fn for_operation(self, operation: ProviderOperation) -> Self {
        match self {
            Self::Failure { failure, message } => Self::Failure {
                failure: failure.for_operation(operation),
                message,
            },
            Self::Combined { primary, secondary } => Self::Combined {
                primary: Box::new(primary.for_operation(operation)),
                secondary,
            },
            Self::PreparationFailed(cause) => {
                Self::PreparationFailed(Box::new(cause.for_operation(operation)))
            }
            Self::PreparationCleanup { cause, cleanup } => Self::PreparationCleanup {
                cause: Box::new(cause.for_operation(operation)),
                cleanup,
            },
            unchanged @ (Self::Contract(_)
            | Self::Cleanup(_)
            | Self::Unsupported(_)
            | Self::Observation(_)
            | Self::RuntimeVersion(_)
            | Self::RuntimeLaunch { .. }
            | Self::NotConsumed
            | Self::MutationUnconfirmed
            | Self::Cancelled
            | Self::Interrupted
            | Self::Retryable(_)
            | Self::Delivery(_)) => unchanged,
        }
    }

    /// Identify cancellation without hiding an independent cleanup or transport failure.
    pub fn is_clean_cancellation(&self) -> bool {
        match self {
            Self::Cancelled => true,
            Self::PreparationFailed(cause) => cause.is_clean_cancellation(),
            Self::Combined { primary, secondary } => {
                primary.is_clean_cancellation() && secondary.iter().all(Self::is_clean_cancellation)
            }
            Self::Contract(_)
            | Self::Failure { .. }
            | Self::Cleanup(_)
            | Self::Unsupported(_)
            | Self::Observation(_)
            | Self::RuntimeVersion(_)
            | Self::RuntimeLaunch { .. }
            | Self::PreparationCleanup { .. }
            | Self::NotConsumed
            | Self::MutationUnconfirmed
            | Self::Interrupted
            | Self::Retryable(_)
            | Self::Delivery(_) => false,
        }
    }

    /// Resolve facts and text from the same cause even through nested cleanup reports.
    fn primary_diagnostic(&self) -> &Self {
        let mut cause = self.primary_cause();
        while let Self::Cleanup(report) = cause {
            let Some(origin) = report.origin() else {
                break;
            };
            cause = origin.primary_cause();
        }
        cause
    }
}

impl std::fmt::Display for ProviderError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Contract(error) => std::fmt::Display::fmt(error, formatter),
            Self::Failure { failure, .. } => match self.message() {
                Some(message) => {
                    write!(formatter, "provider {:?} failed: {message}", failure.operation())
                }
                None => std::fmt::Display::fmt(failure, formatter),
            },
            Self::Combined { primary, secondary } => {
                std::fmt::Display::fmt(primary, formatter)?;
                for error in secondary {
                    write!(formatter, "; cleanup: {error}")?;
                }
                Ok(())
            }
            Self::Cleanup(error) => std::fmt::Display::fmt(error, formatter),
            Self::Unsupported(error) => std::fmt::Display::fmt(error, formatter),
            Self::Observation(error) => write!(formatter, "provider observation failed: {error}"),
            Self::RuntimeVersion(error) => std::fmt::Display::fmt(error, formatter),
            Self::RuntimeLaunch {
                provider,
                runtime,
                failure,
            } => write!(
                formatter,
                "cannot launch provider {provider} (`{}`): {failure}. Check its installation or provider settings",
                runtime.display()
            ),
            Self::PreparationFailed(error) => {
                write!(formatter, "provider preparation failed: {error}")
            }
            Self::PreparationCleanup { cause, cleanup } => write!(
                formatter,
                "provider preparation failed: {cause}; cleanup failed: {cleanup}"
            ),
            Self::NotConsumed => formatter.write_str("provider proved input was not consumed"),
            Self::MutationUnconfirmed => {
                formatter.write_str("provider mutation could not be confirmed")
            }
            Self::Cancelled => formatter.write_str("provider execution cancelled"),
            Self::Interrupted => formatter.write_str("provider execution interrupted"),
            Self::Retryable(error) => std::fmt::Display::fmt(error, formatter),
            Self::Delivery(error) => std::fmt::Display::fmt(error, formatter),
        }
    }
}

impl std::error::Error for ProviderError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Contract(error) => Some(error),
            Self::Failure { failure, .. } => Some(failure),
            Self::Combined { primary, .. } => Some(primary.as_ref()),
            Self::Cleanup(error) => Some(error.as_ref()),
            Self::Unsupported(error) => Some(error),
            Self::Observation(error) => Some(error),
            Self::RuntimeVersion(error) => Some(error),
            Self::RuntimeLaunch { failure, .. } => Some(failure),
            Self::PreparationFailed(error) => Some(error.as_ref()),
            Self::PreparationCleanup { cause, .. } => Some(cause.as_ref()),
            Self::Retryable(error) => Some(error.as_ref()),
            Self::Delivery(error) => Some(error),
            Self::NotConsumed | Self::MutationUnconfirmed | Self::Cancelled | Self::Interrupted => {
                None
            }
        }
    }
}

impl From<ProviderFailure> for ProviderError {
    fn from(failure: ProviderFailure) -> Self {
        Self::from_failure(failure, None)
    }
}

impl From<crate::capability::UnsupportedCapability> for ProviderError {
    fn from(error: crate::capability::UnsupportedCapability) -> Self {
        Self::Unsupported(error)
    }
}

impl From<crate::version::RuntimeVersionError> for ProviderError {
    fn from(error: crate::version::RuntimeVersionError) -> Self {
        Self::RuntimeVersion(error)
    }
}

impl From<events::EventDeliveryError> for ProviderError {
    fn from(error: events::EventDeliveryError) -> Self {
        match error {
            events::EventDeliveryError::Observation(failure) => Self::Observation(failure),
            error => Self::Delivery(error),
        }
    }
}

impl From<crate::lifecycle::LifecycleError> for ProviderError {
    fn from(error: crate::lifecycle::LifecycleError) -> Self {
        Self::Contract(error)
    }
}

impl From<crate::identity::IdentityError> for ProviderError {
    fn from(_error: crate::identity::IdentityError) -> Self {
        Self::Contract(crate::lifecycle::LifecycleError::OwnershipMismatch)
    }
}

impl From<crate::session::RecoveryTokenError> for ProviderError {
    fn from(_error: crate::session::RecoveryTokenError) -> Self {
        Self::failure(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::Rejected,
        )
    }
}

impl From<TurnCancelled> for ProviderError {
    fn from(_error: TurnCancelled) -> Self {
        Self::Cancelled
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::error::Error;

    /// Preserve the typed fallback for absent and blank explanations.
    #[test]
    fn provider_error_message_blank_uses_failure_display() {
        for kind in [
            ProviderFailureKind::Authentication,
            ProviderFailureKind::HistoryConflict,
            ProviderFailureKind::Unknown,
        ] {
            let failure = ProviderFailure::new(ProviderOperation::ThreadOpen, kind);
            for message in [None, Some(String::new()), Some(" \n\t\u{2003}".into())] {
                let error = ProviderError::from_failure(failure, message);
                assert!(matches!(error, ProviderError::Failure { message: None, .. }));
                assert_eq!(error.message(), None);
                assert_eq!(error.to_string(), failure.to_string());
                assert_eq!(error.primary_failure(), Some(&failure));
            }
        }
    }

    /// Keep the original text and typed source when only the requested operation changes.
    #[test]
    fn provider_error_message_reattribution_preserves_source_and_terminal_detail() {
        let text = "  未知のエラー\nthread α-42!  ";
        for failure in [
            ProviderFailure::new(ProviderOperation::ThreadOpen, ProviderFailureKind::Unknown),
            ProviderFailure::terminal_inventory(
                ProviderOperation::ThreadOpen,
                crate::terminal::TerminalInventoryError::MissingIdentity,
            ),
        ] {
            let failure =
                failure.at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain);
            let original = ProviderError::from_failure(failure, Some(text.into()));
            let error = original.clone().for_operation(ProviderOperation::TurnStart);
            let expected = failure.for_operation(ProviderOperation::TurnStart);
            assert_eq!(original.primary_failure(), Some(&failure));
            assert_eq!(error.message(), Some(text));
            assert_eq!(error.to_string(), format!("provider TurnStart failed: {text}"));
            assert_eq!(error.primary_failure(), Some(&expected));
            assert_eq!(
                error.source().unwrap().downcast_ref::<ProviderFailure>(),
                Some(&expected)
            );
        }
    }

    /// Keep independent cleanup causes out of the requested operation's diagnostic.
    #[test]
    fn provider_error_message_follows_only_the_primary_cause() {
        let failure = ProviderFailure::new(
            ProviderOperation::TurnStart,
            ProviderFailureKind::ResourceConflict,
        )
        .at_phase(ProviderPhase::Preparation, FailureDisposition::Unchanged);
        let cleanup = ProviderError::from_failure(
            ProviderFailure::new(ProviderOperation::ThreadClose, ProviderFailureKind::Runtime),
            Some("close refused".into()),
        );
        for message in [None, Some("writer busy")] {
            let cause = ProviderError::from_failure(failure, message.map(String::from));
            let error = ProviderError::Combined {
                primary: Box::new(ProviderError::PreparationFailed(Box::new(cause))),
                secondary: vec![cleanup.clone()],
            }
            .for_operation(ProviderOperation::ThreadOpen);
            let expected = failure.for_operation(ProviderOperation::ThreadOpen);
            assert_eq!(error.primary_failure(), Some(&expected));
            assert_eq!(error.message(), message);
            let primary = message.unwrap_or("ResourceConflict");
            assert_eq!(
                error.to_string(),
                format!(
                    "provider preparation failed: provider ThreadOpen failed: {primary}; cleanup: provider ThreadClose failed: close refused"
                )
            );

            let report = ObservationCleanup::new(
                crate::lifecycle::ObservationFailure::LifecycleUnavailable,
                None,
                None,
                None,
            )
            .with_origin(error);
            let wrapped = ProviderError::PreparationCleanup {
                cause: Box::new(ProviderError::Cleanup(report.into())),
                cleanup: Box::new(cleanup.clone()),
            }
            .for_operation(ProviderOperation::TurnStart);
            assert!(matches!(wrapped.primary_cause(), ProviderError::Cleanup(_)));
            assert_eq!(wrapped.primary_failure(), Some(&expected));
            assert_eq!(wrapped.message(), message);
            assert!(!wrapped.is_clean_cancellation());
        }
    }

    /// A thread whose saved history cannot be resumed names the remedy instead of a bare kind.
    #[test]
    fn unresumable_history_names_the_remedy() {
        let message = ProviderFailure::new(
            ProviderOperation::ThreadOpen,
            ProviderFailureKind::HistoryConflict,
        )
        .to_string();
        assert!(message.contains("cannot be resumed"), "{message}");
        assert!(message.contains("/new"), "{message}");
        assert_eq!(
            ProviderFailure::new(
                ProviderOperation::ThreadRewind,
                ProviderFailureKind::HistoryConflict
            )
            .to_string(),
            "provider ThreadRewind failed: HistoryConflict"
        );
    }

    /// Preserve the original failure alongside independently failed collection in UI diagnostics.
    #[test]
    fn cleanup_display_preserves_origin_and_inventory_failure() {
        let origin =
            ProviderFailure::new(ProviderOperation::TurnStart, ProviderFailureKind::Runtime)
                .at_phase(ProviderPhase::Observation, FailureDisposition::Uncertain);
        let collection = ProviderFailure::terminal_inventory(
            ProviderOperation::ThreadClose,
            crate::terminal::TerminalInventoryError::MissingIdentity,
        )
        .at_phase(ProviderPhase::Collection, FailureDisposition::Invalidated);
        let retained: ProviderFailure =
            serde_json::from_value(serde_json::to_value(collection).unwrap()).unwrap();
        let report = ObservationCleanup::new(
            crate::lifecycle::ObservationFailure::LifecycleUnavailable,
            None,
            None,
            Some(CleanupFailure::Failed(Box::new(retained.into()))),
        )
        .with_origin(origin.into());
        let message = report.to_string();
        assert!(
            message.contains("origin: provider TurnStart failed: Runtime"),
            "{message}"
        );
        assert!(
            message.contains("collection: provider ThreadClose failed: Protocol: background terminal identity is missing"),
            "{message}"
        );
        assert!(!report.collected());
        assert_eq!(report.origin().unwrap().to_string(), origin.to_string());
    }
}
