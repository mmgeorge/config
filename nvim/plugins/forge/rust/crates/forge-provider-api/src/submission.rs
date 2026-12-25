use crate::ProviderError;
use async_trait::async_trait;
use std::sync::Arc;

/// Identify the input attempt written to the native transport.
/// The provider can still reject the input after this point.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct SendConfirmation {
    binding: crate::BindingId,
    scope: crate::InvocationScope,
    submission: crate::SubmissionId,
    attempt: crate::SendAttemptId,
}

impl SendConfirmation {
    /// Get the live binding whose adapter owns cancellation and collection.
    pub fn binding(&self) -> &crate::BindingId {
        &self.binding
    }

    /// Get the exact invocation installed before transport handoff.
    pub fn scope(&self) -> &crate::InvocationScope {
        &self.scope
    }

    /// Get the immutable host-issued send attempt installed for this handoff.
    pub fn attempt_id(&self) -> &crate::SendAttemptId {
        &self.attempt
    }

    /// Get the input ID assigned before the send began.
    pub fn submission_id(&self) -> &crate::SubmissionId {
        &self.submission
    }
}

/// Track one native send across thread startup, cancellation and retries.
/// Clones share one attempt. Each retry creates a new tracker.
#[derive(Clone, Debug)]
pub struct SendTracker {
    progress: tokio::sync::watch::Sender<SendProgress>,
}

impl SendTracker {
    /// Subscribe to the send result before binding preparation or after confirmation.
    pub fn subscribe(&self) -> SendConfirmationReceiver {
        SendConfirmationReceiver {
            progress: self.progress.subscribe(),
        }
    }

    /// Bind the input once, after installing its configuration and callbacks.
    pub fn track_input(
        &self,
        binding: crate::BindingId,
        scope: crate::InvocationScope,
        submission: crate::SubmissionId,
        attempt: crate::SendAttemptId,
    ) -> Result<SendReporter, SendBindingError> {
        let installed = self.progress.send_if_modified(|state| {
            if !matches!(state, SendProgress::Preparing) {
                return false;
            }
            *state = SendProgress::Bound;
            true
        });
        if !installed {
            return Err(SendBindingError);
        }
        Ok(SendReporter {
            confirmation: Arc::new(SendConfirmation { binding, scope, submission, attempt }),
            progress: self.progress.clone(),
        })
    }

    /// Mark an unfinished send as uncertain when its worker exits.
    pub fn observe_worker(&self) -> SendWorkerGuard {
        SendWorkerGuard {
            tracker: self.clone(),
        }
    }
}

impl Default for SendTracker {
    fn default() -> Self {
        Self {
            progress: tokio::sync::watch::channel(SendProgress::Preparing).0,
        }
    }
}

/// Preserve a confirmed send if the worker exits during cancellation.
#[must_use = "retain this guard for the native worker's lifetime"]
pub struct SendWorkerGuard {
    tracker: SendTracker,
}

impl Drop for SendWorkerGuard {
    fn drop(&mut self) {
        self.tracker.progress.send_if_modified(|state| match state {
            SendProgress::Preparing | SendProgress::Bound => {
                *state = SendProgress::Lost;
                true
            }
            SendProgress::Confirmed(_) | SendProgress::Lost => false,
        });
    }
}

/// Let the adapter confirm the send once it can cancel and collect the attempt.
#[derive(Clone, Debug)]
pub struct SendReporter {
    confirmation: Arc<SendConfirmation>,
    progress: tokio::sync::watch::Sender<SendProgress>,
}

impl PartialEq for SendReporter {
    fn eq(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.confirmation, &other.confirmation)
    }
}
impl Eq for SendReporter {}

/// Identify the same attempt on replay without keeping the sender or payload alive.
#[derive(Clone)]
pub(crate) struct SendIdentity(std::sync::Weak<SendConfirmation>);

impl PartialEq for SendIdentity {
    fn eq(&self, other: &Self) -> bool {
        self.0.ptr_eq(&other.0)
    }
}
impl Eq for SendIdentity {}

impl SendReporter {
    pub(crate) fn identity(&self) -> SendIdentity {
        SendIdentity(Arc::downgrade(&self.confirmation))
    }

    /// Create a bound input handoff channel for an adapter request.
    pub fn channel(
        binding: crate::BindingId,
        scope: crate::InvocationScope,
        submission: crate::SubmissionId,
        attempt: crate::SendAttemptId,
    ) -> (Self, SendConfirmationReceiver) {
        let tracker = SendTracker::default();
        let receiver = tracker.subscribe();
        let reporter = tracker
            .track_input(binding, scope, submission, attempt)
            .expect("a fresh send tracker has no prior binding");
        (reporter, receiver)
    }

    /// Confirm a bound send once. Late replies cannot revive a lost attempt.
    pub fn confirm(&self) {
        self.progress.send_if_modified(|state| {
            if !matches!(state, SendProgress::Bound) {
                return false;
            }
            *state = SendProgress::Confirmed(Arc::clone(&self.confirmation));
            true
        });
    }

    /// Validate the input attempt and immutable request scope before adapter admission.
    pub fn matches(
        &self,
        binding: &crate::BindingId,
        scope: &crate::InvocationScope,
        submission: &crate::SubmissionId,
        attempt: &crate::SendAttemptId,
    ) -> bool {
        self.confirmation.binding == *binding
            && self.confirmation.scope == *scope
            && self.confirmation.submission == *submission
            && self.confirmation.attempt == *attempt
    }
}

/// Read send confirmation independently of the lifetime of the provider call.
#[derive(Clone, Debug)]
pub struct SendConfirmationReceiver {
    progress: tokio::sync::watch::Receiver<SendProgress>,
}

impl SendConfirmationReceiver {
    /// Read the outcome without waiting. A missing confirmation cannot authorize a retry.
    pub fn current(&self) -> Result<Option<Arc<SendConfirmation>>, SendUnconfirmedError> {
        match &*self.progress.borrow() {
            SendProgress::Confirmed(confirmation) => Ok(Some(Arc::clone(confirmation))),
            SendProgress::Lost => Err(SendUnconfirmedError),
            SendProgress::Preparing | SendProgress::Bound => {
                self.progress.has_changed().map_err(|_| SendUnconfirmedError)?;
                Ok(None)
            }
        }
    }

    /// Wait for the send result independently of the provider's answer.
    pub async fn wait(&mut self) -> Result<Arc<SendConfirmation>, SendUnconfirmedError> {
        let result = self.progress
            .wait_for(|state| matches!(state, SendProgress::Confirmed(_) | SendProgress::Lost))
            .await
            .map_err(|_| SendUnconfirmedError)?;
        match &*result {
            SendProgress::Confirmed(confirmation) => Ok(Arc::clone(confirmation)),
            _ => Err(SendUnconfirmedError),
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
#[error("provider send attempt was already bound or closed")]
pub struct SendBindingError;

#[derive(Clone, Copy, Debug, Eq, PartialEq, thiserror::Error)]
#[error("provider send could not be confirmed")]
pub struct SendUnconfirmedError;

#[derive(Debug)]
enum SendProgress {
    Preparing,
    Bound,
    Confirmed(Arc<SendConfirmation>),
    Lost,
}

/// Record evidence for one native send. Each retry gets a new receipt.
#[async_trait]
pub trait InputReceipt: Send + Sync {
    /// Get the host-generated identity used for native input correlation.
    fn id(&self) -> &crate::SubmissionId;

    /// Get this receipt's current immutable send attempt for native correlation.
    fn attempt_id(&self) -> Result<crate::SendAttemptId, ProviderError>;

    /// Record the start of the send before writing to the provider.
    async fn record_sending(
        self: Arc<Self>,
        token: Option<crate::RecoveryToken>,
    ) -> Result<(), ProviderError>;

    /// Record the provider's acceptance of the input.
    async fn record_accepted(
        self: Arc<Self>,
        receipt: Option<crate::RecoveryToken>,
    ) -> Result<(), ProviderError>;

    /// Record an explicit native rejection that proves input was not accepted.
    async fn record_rejected(self: Arc<Self>, reason: ProviderError) -> Result<(), ProviderError>;

    /// Record a failure without treating missing acknowledgment as rejection.
    async fn record_failure(self: Arc<Self>, reason: ProviderError) -> Result<(), ProviderError>;
}
