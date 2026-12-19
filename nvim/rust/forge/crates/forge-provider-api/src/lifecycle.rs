//! Execution completion independent of native request acknowledgment and turn boundaries.

use std::fmt;
use std::sync::Arc;

use serde::{Deserialize, Serialize};

use crate::completion::{ProviderCompletion, TurnMetrics};

/// Identifies an existing input journal record without creating another identity space.
#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(try_from = "String", into = "String")]
pub struct SubmissionId(String);

impl SubmissionId {
    /// Get the journal's original identity.
    pub fn as_str(&self) -> &str {
        &self.0
    }
}

impl TryFrom<String> for SubmissionId {
    type Error = LifecycleError;

    /// Validate a journal identity at the boundary.
    fn try_from(value: String) -> Result<Self, Self::Error> {
        if value.trim().is_empty() {
            return Err(LifecycleError::EmptySubmission);
        }
        Ok(Self(value))
    }
}

impl TryFrom<&str> for SubmissionId {
    type Error = LifecycleError;

    fn try_from(value: &str) -> Result<Self, Self::Error> {
        value.parse()
    }
}

impl std::str::FromStr for SubmissionId {
    type Err = LifecycleError;

    /// Validate a borrowed identity without interpreting its opaque contents.
    fn from_str(value: &str) -> Result<Self, Self::Err> {
        value.to_owned().try_into()
    }
}

impl From<SubmissionId> for String {
    /// Encode the original journal identity without adding a prefix.
    fn from(value: SubmissionId) -> Self {
        value.0
    }
}

/// Reject malformed lifecycle ownership before publication or after decoding.
#[derive(Clone, Debug, Eq, PartialEq)]
pub enum LifecycleError {
    /// A journal identity was empty.
    EmptySubmission,
    /// A retained mutation operation identity was empty.
    EmptyOperation,
    /// A journal delivery-attempt identity was empty.
    EmptyDeliveryAttempt,
    /// A binding-scoped terminal identity was empty.
    EmptyTerminal,
    /// The execution address belongs to a different invocation.
    OwnershipMismatch,
    /// Terminal coverage repeats an input journal identity.
    DuplicateSubmission(SubmissionId),
    /// A state transition references an input that was never admitted.
    UnknownSubmission(SubmissionId),
    /// An immutable delivery result was replaced by a conflicting result.
    DeliveryConflict(SubmissionId),
    /// A native execution was not started before its terminal evidence arrived.
    UnknownExecution,
    /// A completed execution was assigned a second terminal result.
    TerminalConflict,
}

impl fmt::Display for LifecycleError {
    /// Describe the invalid lifecycle contract at a diagnostic boundary.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::EmptySubmission => f.write_str("submission identity is empty"),
            Self::EmptyOperation => f.write_str("provider operation identity is empty"),
            Self::EmptyDeliveryAttempt => f.write_str("delivery attempt identity is empty"),
            Self::EmptyTerminal => f.write_str("provider terminal identity is empty"),
            Self::OwnershipMismatch => {
                f.write_str("execution address belongs to another invocation")
            }
            Self::DuplicateSubmission(id) => {
                write!(f, "terminal coverage repeats submission {}", id.as_str())
            }
            Self::UnknownSubmission(id) => write!(f, "submission {} was not admitted", id.as_str()),
            Self::DeliveryConflict(id) => {
                write!(f, "conflicting delivery for submission {}", id.as_str())
            }
            Self::UnknownExecution => {
                f.write_str("terminal evidence has no matching execution start")
            }
            Self::TerminalConflict => f.write_str("execution already has terminal evidence"),
        }
    }
}

impl std::error::Error for LifecycleError {}

/// Carry all observed native metadata over the internal event transport.
/// The persisted completion representation continues to omit transient metrics.
#[derive(Clone, Debug, Serialize, Deserialize, Eq, PartialEq)]
pub struct CompletionSnapshot {
    native: ProviderCompletion,
    metrics: TurnMetrics,
}

impl From<ProviderCompletion> for CompletionSnapshot {
    /// Capture transient metrics separately from the persisted representation.
    fn from(native: ProviderCompletion) -> Self {
        let ProviderCompletion {
            provider_session_id,
            provider_checkpoint_id,
            evidence,
            capability,
            runtime,
            metrics,
        } = native;
        Self {
            native: ProviderCompletion {
                provider_session_id,
                provider_checkpoint_id,
                evidence,
                capability,
                runtime,
                metrics: TurnMetrics::default(),
            },
            metrics,
        }
    }
}

impl From<CompletionSnapshot> for ProviderCompletion {
    /// Restore the complete native observations at host settlement.
    fn from(snapshot: CompletionSnapshot) -> Self {
        let CompletionSnapshot { native, metrics } = snapshot;
        let ProviderCompletion {
            provider_session_id,
            provider_checkpoint_id,
            evidence,
            capability,
            runtime,
            metrics: _,
        } = native;
        Self {
            provider_session_id,
            provider_checkpoint_id,
            evidence,
            capability,
            runtime,
            metrics,
        }
    }
}

/// Classify why reliable execution observation ended without proving native completion.
#[derive(Clone, Copy, Debug, Serialize, Deserialize, Eq, PartialEq)]
#[serde(rename_all = "snake_case")]
pub enum ObservationFailureKind {
    /// The native operation has no supported correlated terminal signal.
    LifecycleUnavailable,
    /// A bounded transport could not retain all required observations.
    Overflow,
    /// The native stream ended outside intentional session teardown.
    Disconnected,
    /// Required native data violated the adapter's protocol.
    Protocol,
    /// Foreground work conflicts with another admitted exchange on the same owner.
    OwnershipConflict,
    /// New execution arrived after the invocation's foreground receiver was released.
    UnexpectedExecution,
}

/// Explain observation loss while optionally retaining its original typed cause.
///
/// Causes remain in memory and are excluded from serialization. The serialized `kind` field
/// remains unchanged, so wire consumers continue to receive the existing classification.
/// Equality compares only that classification because native causes are not wire identity.
#[derive(Clone, Serialize, Deserialize)]
pub struct ObservationFailure {
    kind: ObservationFailureKind,
    #[serde(skip)]
    causes: Vec<ObservationCause>,
}

#[derive(Clone)]
struct ObservationCause {
    diagnostic: &'static str,
    source: Arc<dyn std::error::Error + Send + Sync>,
}

impl ObservationFailure {
    /// Create a classified observation failure without an attached source.
    pub const fn new(kind: ObservationFailureKind) -> Self {
        Self {
            kind,
            causes: Vec::new(),
        }
    }

    /// Attach a safe diagnostic while retaining the original typed error as a source.
    pub fn with_cause(
        mut self,
        diagnostic: &'static str,
        source: impl std::error::Error + Send + Sync + 'static,
    ) -> Self {
        self.causes.push(ObservationCause {
            diagnostic,
            source: Arc::new(source),
        });
        self
    }

    /// Retain the adapter stage even when a lower layer already classified the loss.
    /// Keep the underlying observation's kind and avoid rendering its heading twice.
    pub fn at_provider_stage(self, stage: &'static str, error: &crate::ProviderError) -> Self {
        let classified = match error.primary_cause() {
            crate::ProviderError::Observation(cause) => cause.clone(),
            _ => self,
        };
        classified.with_cause(stage, error.clone())
    }

    /// Get the observation classification independently of any attached cause.
    pub const fn kind(&self) -> ObservationFailureKind {
        self.kind
    }

    /// Visit only static operation labels for diagnostics that must exclude payloads.
    pub fn diagnostics(&self) -> impl Iterator<Item = &'static str> + '_ {
        self.causes.iter().map(|cause| cause.diagnostic)
    }

    /// Visit every retained typed cause in the order it was attached.
    pub fn causes(&self) -> impl Iterator<Item = &(dyn std::error::Error + 'static)> {
        self.causes
            .iter()
            .map(|cause| cause.source.as_ref() as &(dyn std::error::Error + 'static))
    }

    /// Construct an ownership conflict and retain the rejecting source site.
    #[track_caller]
    pub fn ownership_conflict() -> Self {
        let site = std::panic::Location::caller();
        RAISED_CONFLICT_SITE.set(Some(site));
        Self::new(ObservationFailureKind::OwnershipConflict)
    }
}

#[allow(non_upper_case_globals)]
impl ObservationFailure {
    /// Classify unavailable native lifecycle observation.
    pub const LifecycleUnavailable: Self = Self::new(ObservationFailureKind::LifecycleUnavailable);
    /// Classify bounded observation overflow.
    pub const Overflow: Self = Self::new(ObservationFailureKind::Overflow);
    /// Classify an unexpected native stream close.
    pub const Disconnected: Self = Self::new(ObservationFailureKind::Disconnected);
    /// Classify malformed native protocol evidence.
    pub const Protocol: Self = Self::new(ObservationFailureKind::Protocol);
    /// Classify conflicting execution ownership.
    pub const OwnershipConflict: Self = Self::new(ObservationFailureKind::OwnershipConflict);
    /// Classify execution after its input was settled.
    pub const UnexpectedExecution: Self = Self::new(ObservationFailureKind::UnexpectedExecution);
}

impl fmt::Debug for ObservationFailure {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("ObservationFailure")
            .field("kind", &self.kind)
            .field(
                "diagnostics",
                &self
                    .causes
                    .iter()
                    .map(|cause| cause.diagnostic)
                    .collect::<Vec<_>>(),
            )
            .finish()
    }
}

impl PartialEq for ObservationFailure {
    fn eq(&self, other: &Self) -> bool {
        self.kind == other.kind
    }
}

impl Eq for ObservationFailure {}

thread_local! {
    /// Retain the most recent conflict site until its receiving owner observes the failure.
    static RAISED_CONFLICT_SITE: std::cell::Cell<Option<&'static std::panic::Location<'static>>> =
        const { std::cell::Cell::new(None) };
}

/// Take the source location of the conflict most recently raised on this thread.
/// Ownership checks run synchronously in the receiving owner's update. A conflict raised on
/// another thread or already taken reads as `None`.
pub fn take_ownership_conflict_site() -> Option<String> {
    RAISED_CONFLICT_SITE.take().map(ToString::to_string)
}

impl fmt::Display for ObservationFailure {
    /// Describe the loss without treating it as native terminal evidence.
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self.kind {
            ObservationFailureKind::LifecycleUnavailable => {
                formatter.write_str("native lifecycle observation is unavailable")
            }
            ObservationFailureKind::Overflow => {
                formatter.write_str("provider observation queue overflowed")
            }
            ObservationFailureKind::Disconnected => {
                formatter.write_str("provider observation disconnected")
            }
            ObservationFailureKind::Protocol => {
                formatter.write_str("provider observation violated its protocol")
            }
            ObservationFailureKind::OwnershipConflict => {
                formatter.write_str("provider execution conflicts with the admitted owner")
            }
            ObservationFailureKind::UnexpectedExecution => {
                formatter.write_str("provider started new execution after its input was settled")
            }
        }?;
        for cause in &self.causes {
            write!(formatter, ": {}", cause.diagnostic)?;
            // Only normalized provider explanations are safe to forward to the editor.
            // Native error displays can contain request payloads or credentials.
            if let Some(error) = cause.source.downcast_ref::<crate::ProviderError>() {
                if matches!(error.primary_cause(), crate::ProviderError::Observation(_)) {
                    continue;
                }
                if let crate::ProviderError::Failure { failure, .. } = error {
                    write!(
                        formatter,
                        " [{:?}, {:?}, {:?}, {:?}]",
                        failure.operation(),
                        failure.kind(),
                        failure.phase(),
                        failure.disposition()
                    )?;
                    if let Some(detail) = failure.terminal_inventory_error() {
                        write!(formatter, " {detail}")?;
                    }
                    if let Some(message) = error.message().filter(|text| *text != cause.diagnostic) {
                        write!(formatter, ": {message}")?;
                    }
                } else {
                    write!(formatter, ": {error}")?;
                }
            }
        }
        Ok(())
    }
}

impl std::error::Error for ObservationFailure {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        self.causes
            .first()
            .map(|cause| cause.source.as_ref() as &(dyn std::error::Error + 'static))
    }
}
