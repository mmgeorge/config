use crate::session::provider::ThreadScope;
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock, Weak},
};

use super::ProviderRequest;
use super::request::{SubmissionScope, SubmittedInput};
use crate::error::{Context, Result, ensure};
use forge_provider_api::{SendAttemptId, RecoveryToken, SubmissionId};
use serde::Serialize;

#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
/// Live handoff evidence for one provider send.
pub enum SubmissionStatus {
    /// No adapter has crossed the dispatch boundary.
    Prepared,
    /// Dispatch may have happened. Only an explicit user prompt retry can replace an uncertain send.
    Sending { target: Option<RecoveryToken> },
    /// Provider acknowledgment or correlated native history proves acceptance.
    Accepted {
        receipt: Option<RecoveryToken>,
        target: Option<RecoveryToken>,
    },
    /// The user explicitly cancelled this submission.
    Cancelled,
    /// The user discarded input whose delivery stayed uncertain. The provider may or may not
    /// hold it, so the record is terminal: it never returns to Prepared, never accepts later
    /// evidence, and no longer blocks dispatch of other input.
    Discarded,
}

impl SubmissionStatus {
    /// Require unsent input while preserving cancellation and previous delivery evidence.
    fn require_prepared(&self) -> Result<(), super::ProviderError> {
        match self {
            Self::Prepared => Ok(()),
            Self::Cancelled | Self::Discarded => Err(super::ProviderError::Cancelled),
            Self::Sending { .. } => Err(super::ProviderError::MutationUnconfirmed),
            Self::Accepted { .. } => Err(super::ProviderError::from(
                forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::WrongInvocation,
                ),
            )),
        }
    }
}

/// Certify whether Stop won the handoff race.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum SubmissionRetirement {
    /// Cancellation won before the adapter could begin dispatch.
    Cancelled,
    /// Dispatch may already have happened; retirement does not authorize replay.
    Sending,
    /// The provider accepted the input.
    Accepted,
}

#[derive(Clone, Debug)]
/// Live request and handoff evidence for one input identity.
pub struct SubmissionRecord {
    /// Identity for the current native send attempt.
    pub(crate) attempt_id: SendAttemptId,
    /// Preserve history ownership across native retries.
    retention: InputRetention,
    pub input_message_id: Option<String>,
    /// Exact task observation authority captured before this input can dispatch.
    pub(crate) task_receipt: Option<crate::session::tasks::TaskReceiptPermit>,
    steering: Option<SteeringTarget>,
    retirement: Option<RetirementIntent>,
    /// Host-generated UUID, also used for native input correlation.
    pub id: String,
    /// Original request, including typed input and durable attachment references.
    pub request: SubmittedInput,
    /// Current native send state.
    pub send_state: SubmissionStatus,
    /// Concrete failure reported by the send owner.
    pub error: Option<String>,
}

impl SubmissionRecord {
    /// Get the immutable prompt for user steering and recall.
    pub(crate) fn prompt_id(&self) -> Option<crate::history::PromptId> {
        match self.retention {
            InputRetention::Authored(prompt) => Some(prompt),
            InputRetention::Queued | InputRetention::Workflow | InputRetention::Transient => None,
        }
    }

    /// Check whether Stop may restore this input to the composer.
    pub(crate) fn belongs_to_queue(&self) -> bool {
        matches!(
            self.retention,
            InputRetention::Authored(_) | InputRetention::Queued
        )
    }

    /// Check whether only the captured invocation may receive this notice.
    pub(crate) fn transient(&self) -> bool {
        self.retention == InputRetention::Transient
    }

    /// Get the exchange invocation that received this send attempt.
    pub(crate) fn current_steering_attempt(
        &self,
    ) -> Option<(
        &forge_provider_api::InvocationScope,
        forge_exchange::input::InputRoute,
    )> {
        self.steering
            .as_ref()
            .filter(|target| target.attempt == self.attempt_id)
            .map(|target| (&target.scope, target.route))
    }

    fn can_steer(&self, scope: &forge_provider_api::InvocationScope, attempt: &SendAttemptId) -> bool {
        self.attempt_id == *attempt
            && self.send_state == SubmissionStatus::Prepared
            && self.current_steering_attempt() == Some((scope, forge_exchange::input::InputRoute::Steering))
    }

    /// Get whether the receipt originated in the steering lane before its current attempt.
    pub(crate) fn has_steering_history(&self) -> bool {
        self.steering.is_some()
    }

    /// Check whether retirement committed an instruction to retain the unsent draft.
    pub(crate) fn returns_to_queue(&self) -> bool {
        matches!(
            self.retirement,
            Some(RetirementIntent::ReturnToQueue | RetirementIntent::ReturnAfterStop)
        )
    }

    pub(crate) fn retired_for_stop(&self) -> bool {
        matches!(
            self.retirement,
            Some(
                RetirementIntent::ReturnAfterStop
                    | RetirementIntent::StoppedAfterHandoff
                    | RetirementIntent::RestoreDraftAfterStop
            )
        )
    }
}

/// Record why the live input owner retired an attempt.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum RetirementIntent {
    ReturnToQueue,
    ReturnAfterStop,
    StoppedAfterHandoff,
    RestoreDraftAfterStop,
}

/// Bind steering evidence to the invocation and attempt whose transcript can record it.
#[derive(Clone, Debug)]
struct SteeringTarget {
    attempt: SendAttemptId,
    scope: forge_provider_api::InvocationScope,
    route: forge_exchange::input::InputRoute,
}

/// Specify how the native attempt relates to the admitted input.
pub(crate) enum SubmissionPolicy {
    Editable(crate::session::command::InputId),
    Immutable(crate::session::command::InputId),
    Notice(crate::session::command::InputId),
}

/// Keep the original prompt identity only for inputs owned by the composer.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum InputRetention {
    Authored(crate::history::PromptId),
    Queued,
    Workflow,
    Transient,
}

impl InputRetention {
    /// Preserve non-prompt queue entries such as typed session messages.
    fn queued(request: &ProviderRequest) -> Self {
        request
            .input
            .prompt_id()
            .map_or(Self::Queued, Self::Authored)
    }
}

/// Live send attempts for a host. History records the admitted workflow input.
pub(crate) struct SubmissionStore {
    attempt_list: Mutex<Vec<LiveAttempt>>,
    live: Mutex<HashMap<String, Weak<Submission>>>,
}

struct LiveAttempt {
    provider: super::ProviderId,
    record: Arc<SubmissionRecord>,
}

impl SubmissionStore {
    /// Journal a newly authored recovery instruction separately from the original user input.
    pub(crate) fn prepare_continuation(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
    ) -> Result<Arc<Submission>> {
        self.prepare_record(request, provider, None, InputRetention::Workflow)
    }

    pub(crate) fn submission(self: &Arc<Self>, id: &str) -> Result<Arc<Submission>> {
        if let Some(submission) = self
            .live
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("submission registry lock poisoned"))?
            .get(id)
            .and_then(Weak::upgrade)
        {
            return Ok(submission);
        }
        let attempt_list = self.attempt_list.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("send-attempt store lock poisoned")
        })?;
        let mut live = self.live.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("submission registry lock poisoned")
        })?;
        if let Some(submission) = live.get(id).and_then(Weak::upgrade) {
            return Ok(submission);
        }
        let record = attempt_list
            .iter()
            .find(|attempt| attempt.record.id == id)
            .map(|attempt| attempt.record.clone())
            .context("send attempt is no longer live")?;
        self.retain_submission(&mut live, record)
    }

    fn retain_submission(
        self: &Arc<Self>,
        live: &mut HashMap<String, Weak<Submission>>,
        record: Arc<SubmissionRecord>,
    ) -> Result<Arc<Submission>> {
        let accepted = matches!(record.send_state, SubmissionStatus::Accepted { .. });
        let submission = Arc::new(Submission {
            store: self.clone(),
            id: SubmissionId::try_from(record.id.clone())?,
            record: Mutex::new(record),
            acceptance: tokio::sync::watch::channel(accepted).0,
            input_appended: tokio::sync::watch::channel(false).0,
            steering_queued: tokio::sync::watch::channel(false).0,
            send_workers: Mutex::new(SendWorkers::default()),
        });
        live.retain(|_, entry| entry.strong_count() > 0);
        live.insert(submission.id().to_owned(), Arc::downgrade(&submission));
        Ok(submission)
    }
    /// Get the host process’s send-attempt registry for this history root.
    pub fn open(root: &Path) -> Result<Arc<Self>> {
        static STORE: OnceLock<Mutex<HashMap<PathBuf, Weak<SubmissionStore>>>> = OnceLock::new();
        std::fs::create_dir_all(root)?;
        let key = std::fs::canonicalize(root)?;
        let mut store = STORE.get_or_init(Default::default).lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("submission store registry lock poisoned")
        })?;
        store.retain(|_, entry| entry.strong_count() > 0);
        if let Some(existing) = store.get(&key).and_then(Weak::upgrade) {
            return Ok(existing);
        }
        let created = Arc::new(Self {
            attempt_list: Mutex::new(Vec::new()),
            live: Mutex::new(HashMap::new()),
        });
        store.insert(key, Arc::downgrade(&created));
        Ok(created)
    }

    /// Publish a mutation while the attempt store owns its serialization lock.
    fn publish(
        &self,
        attempt_list: &mut [LiveAttempt],
        record: SubmissionRecord,
    ) -> Result<Arc<SubmissionRecord>> {
        let record = Arc::new(record);
        let current = attempt_list
            .iter_mut()
            .find(|attempt| attempt.record.id == record.id)
            .context("send attempt is no longer live")?;
        current.record = record.clone();
        if let Some(submission) = self
            .live
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("submission registry lock poisoned"))?
            .get(&record.id)
            .and_then(Weak::upgrade)
        {
            *submission.record.lock().map_err(|_| {
                crate::error::HarnessError::Poisoned("submission state lock poisoned")
            })? = Arc::clone(&record);
        }
        Ok(record)
    }

    /// Saves the original input before host admission or provider preparation.
    pub fn prepare(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
    ) -> Result<Arc<Submission>> {
        self.prepare_record(request, provider, None, InputRetention::queued(request))
    }

    fn prepare_record(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
        input_message_id: Option<String>,
        retention: InputRetention,
    ) -> Result<Arc<Submission>> {
        let record = SubmissionRecord {
            attempt_id: SendAttemptId::new(uuid::Uuid::new_v4().to_string())?,
            retention,
            input_message_id,
            task_receipt: None,
            steering: None,
            retirement: None,
            id: uuid::Uuid::new_v4().to_string(),
            request: request.submitted_input(),
            send_state: SubmissionStatus::Prepared,
            error: None,
        };
        request.thread()?;
        let mut attempt_list = self.attempt_list.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("send-attempt store lock poisoned")
        })?;
        if let Some(input_id) = &record.input_message_id
            && let Some(attempt) = attempt_list.iter().rev().find(|attempt| {
                attempt.record.input_message_id.as_ref() == Some(input_id)
                    && attempt.record.request.scope.session_id == record.request.scope.session_id
            })
        {
            let mut existing = attempt.record.as_ref().clone();
            ensure!(
                attempt.provider == provider,
                super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::Protocol,
                ))
            );
            let editable = record.belongs_to_queue();
            ensure!(
                existing.belongs_to_queue() == editable
                    && existing.transient() == record.transient(),
                "submission retry changed input ownership"
            );
            let fresh_retry = editable && existing.error.is_some();
            if !fresh_retry && existing.request.input != request.input {
                ensure!(
                    editable
                        && matches!(
                            existing.send_state,
                            SubmissionStatus::Prepared | SubmissionStatus::Cancelled
                        ),
                    super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderErrorKind::Protocol,
                    ))
                );
                existing.send_state = SubmissionStatus::Cancelled;
                self.publish(&mut attempt_list, existing)?;
            } else if !fresh_retry {
                let id = existing.id.clone();
                if existing.send_state == SubmissionStatus::Cancelled {
                    existing.send_state = SubmissionStatus::Prepared;
                    existing.error = None;
                    existing.retirement = None;
                    if existing.steering.take().is_some() {
                        existing.attempt_id = record.attempt_id.clone();
                    }
                    self.publish(&mut attempt_list, existing)?;
                }
                drop(attempt_list);
                return self.submission(&id);
            }
        }
        let record = Arc::new(record);
        attempt_list.push(LiveAttempt {
            provider,
            record: record.clone(),
        });
        let mut live = self.live.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("submission registry lock poisoned")
        })?;
        self.retain_submission(&mut live, record)
    }

    /// Get the typed input most recently journaled under one input identity of one session.
    ///
    /// A turn that Harness stopped and runs again replays this input. A logical input keeps its
    /// identity across delivery attempts, so the newest record holds its current content, and a
    /// host-authored continuation, which has no input identity, never replaces it.
    pub(crate) fn latest_input(
        &self,
        session_id: &str,
        input_message_id: &str,
    ) -> Result<Option<super::ProviderInput>> {
        Ok(self
            .latest_input_record(session_id, input_message_id)?
            .map(|record| record.request.input.clone()))
    }

    pub(crate) fn latest_input_record(
        &self,
        session_id: &str,
        input_message_id: &str,
    ) -> Result<Option<Arc<SubmissionRecord>>> {
        let attempt_list = self.attempt_list.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("send-attempt store lock poisoned")
        })?;
        Ok(attempt_list
            .iter()
            .rev()
            .map(|attempt| &attempt.record)
            .find(|record| {
                record.input_message_id.as_deref() == Some(input_message_id)
                    && record.request.scope.session_id.as_str() == session_id
            })
            .cloned())
    }

    /// Check whether another send can claim this pending message without duplicate delivery.
    pub(crate) fn can_send_pending(
        &self,
        session_id: &str,
        id: &str,
        active: Option<&super::InvocationScope>,
    ) -> crate::error::Result<bool> {
        Ok(self
            .latest_input_record(session_id, id)?
            .is_none_or(|record| match record.send_state {
                SubmissionStatus::Prepared => true,
                SubmissionStatus::Cancelled => match record.current_steering_attempt() {
                    Some((scope, _)) => Some(scope) != active,
                    None => record.returns_to_queue(),
                },
                SubmissionStatus::Sending { .. }
                | SubmissionStatus::Accepted { .. }
                | SubmissionStatus::Discarded => false,
            }))
    }

    /// Persist identified input with the actual invocation preferences selected by its owner.
    pub(crate) fn prepare_input_request(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
        policy: SubmissionPolicy,
    ) -> std::result::Result<Arc<Submission>, super::ProviderError> {
        let (id, retention) = match policy {
            SubmissionPolicy::Editable(id) => (id, InputRetention::queued(request)),
            SubmissionPolicy::Immutable(id) => (id, InputRetention::Workflow),
            SubmissionPolicy::Notice(id) => (id, InputRetention::Transient),
        };
        self.prepare_record(request, provider, Some(id.as_str().into()), retention)
            .map_err(submission_error)
    }

    /// Construct legacy catalog-only steering receipts for journal and transport fixtures.
    #[cfg(test)]
    pub(crate) fn prepare_steering(
        self: &Arc<Self>,
        catalog: &super::ProviderSessionSettings,
        input: super::ProviderInput,
        provider: super::ProviderId,
    ) -> Result<Arc<Submission>> {
        self.prepare_input(catalog, input, provider, None)
    }

    /// Construct catalog-only input for fixtures that do not select an invocation profile.
    #[cfg(test)]
    pub(crate) fn prepare_input(
        self: &Arc<Self>,
        catalog: &super::ProviderSessionSettings,
        input: super::ProviderInput,
        provider: super::ProviderId,
        input_message_id: Option<String>,
    ) -> Result<Arc<Submission>> {
        let request = Self::input_request(catalog, input);
        self.prepare_record(
            &request,
            provider,
            input_message_id,
            InputRetention::queued(&request),
        )
    }

    /// Build a test request without adding invocation choices to discovery contracts.
    #[cfg(test)]
    fn input_request(
        catalog: &super::ProviderSessionSettings,
        input: super::ProviderInput,
    ) -> ProviderRequest {
        ProviderRequest {
            send_tracker: forge_provider_api::submission::SendTracker::default(),
            harness_session_id: catalog.harness_session_id.clone(),
            workspace: catalog.workspace.clone(),
            input,
            mode: super::PromptMode::Chat,
            model: "default".into(),
            effort: String::new(),
            context_window: None,
            service_tier: Default::default(),
            access: catalog.access.clone(),
            approval_mode: catalog.approval_mode,
            provider_session_id: catalog.provider_session_id.clone(),
            submission: None,
            pending_inputs: Default::default(),
            pending_message_ids: Vec::new(),
            control_context: None,
        }
    }
}

impl std::fmt::Debug for SubmissionStore {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("SubmissionStore")
            .finish_non_exhaustive()
    }
}

/// Record the provider's answer for a submitted input.
#[derive(Debug)]
pub struct Submission {
    store: Arc<SubmissionStore>,
    id: SubmissionId,
    record: Mutex<Arc<SubmissionRecord>>,
    acceptance: tokio::sync::watch::Sender<bool>,
    input_appended: tokio::sync::watch::Sender<bool>,
    steering_queued: tokio::sync::watch::Sender<bool>,
    send_workers: Mutex<SendWorkers>,
}

/// Keep each reply tied to its send even after rejection gives the input a new attempt ID.
#[derive(Clone)]
pub(super) struct SendAttempt {
    pub(super) submission: Arc<Submission>,
    pub(super) attempt_id: SendAttemptId,
}

#[derive(Debug, Default)]
struct SendWorkers {
    prompt: bool,
    steering: bool,
}

/// Identify the lifetime released by one dispatch guard.
#[derive(Clone, Copy)]
enum SendKind {
    Prompt,
    Steering,
}

/// Own the worker's dispatch slot until the operation completes or is cancelled.
pub(crate) struct SendGuard {
    submission: Arc<Submission>,
    operation: SendKind,
}

impl Drop for SendGuard {
    fn drop(&mut self) {
        let mut workers = self
            .submission
            .send_workers
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        match self.operation {
            SendKind::Prompt => workers.prompt = false,
            SendKind::Steering => workers.steering = false,
        }
    }
}

impl Submission {
    /// Capture the attempt before giving its callbacks to the provider.
    pub(crate) fn receipt_for_attempt(
        self: &Arc<Self>,
    ) -> Result<Arc<dyn forge_provider_api::submission::InputReceipt>, super::ProviderError> {
        let attempt_id = self.record().map_err(submission_error)?.attempt_id.clone();
        Ok(Arc::new(SendAttempt {
            submission: self.clone(),
            attempt_id,
        }))
    }
    /// Bind receipt authority once while native delivery is still provably unstarted.
    pub(crate) fn bind_task_receipt(
        &self,
        permit: crate::session::tasks::TaskReceiptPermit,
    ) -> Result<()> {
        self.update(|record| {
            if let Some(existing) = &record.task_receipt {
                ensure!(
                    existing == &permit,
                    "submission task receipt authority changed"
                );
                return Ok(());
            }
            ensure!(
                record.send_state == SubmissionStatus::Prepared,
                "task receipt authority must be bound before dispatch"
            );
            record.task_receipt = Some(permit);
            Ok(())
        })
    }

    /// Check that this invocation owns the input and can send it.
    pub(super) fn validate_send(&self, scope: &SubmissionScope) -> Result<()> {
        let record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("submission state lock poisoned"))?;
        ensure!(
            scope == &record.request.scope,
            super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Protocol,
            ))
        );
        let error = match &record.send_state {
            SubmissionStatus::Prepared => return Ok(()),
            SubmissionStatus::Sending { .. } => super::ProviderError::MutationUnconfirmed,
            SubmissionStatus::Accepted { .. } => {
                super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderErrorKind::Rejected,
                ))
            }
            SubmissionStatus::Cancelled | SubmissionStatus::Discarded => {
                super::ProviderError::Cancelled
            }
        };
        Err(error.into())
    }

    /// Bind the native send to this attempt and its thread.
    pub(super) fn track_send(
        &self,
        tracker: &forge_provider_api::submission::SendTracker,
        binding: forge_provider_api::BindingId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::submission::SendReporter, forge_provider_api::ProviderError>
    {
        let invalid = || {
            forge_provider_api::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Protocol,
            ))
        };
        let record = self
            .record()
            .map_err(|error| invalid().with_source(error))?;
        if record.request.thread()? != scope.thread() {
            return Err(invalid());
        }
        tracker
            .track_input(binding, scope, self.id.clone(), record.attempt_id.clone())
            .map_err(|error| invalid().with_source(error))
    }

    /// Own this live steering attempt without authorizing replay of uncertain input.
    pub(crate) fn begin_steering(self: &Arc<Self>) -> Result<SendGuard> {
        let guard = self.begin_send(SendKind::Steering)?;
        self.steering_queued.send_replace(false);
        Ok(guard)
    }

    /// Retain a pending prompt response as live work without inventing acceptance.
    pub(crate) fn begin_prompt(self: &Arc<Self>) -> Result<SendGuard> {
        self.begin_send(SendKind::Prompt)
    }

    /// Admit one operation under the journal's write gate before its first native write.
    fn begin_send(self: &Arc<Self>, operation: SendKind) -> Result<SendGuard> {
        let _attempt_list = self.store.attempt_list.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("send-attempt store lock poisoned")
        })?;
        self.record()?.send_state.require_prepared()?;
        let mut workers = self.send_workers.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("submission dispatch lock poisoned")
        })?;
        // A refused steer can start a prompt before its steering worker exits.
        ensure!(!workers.prompt, "input already has a dispatch worker");
        match operation {
            SendKind::Prompt => workers.prompt = true,
            SendKind::Steering => {
                ensure!(!workers.steering, "input already has a dispatch worker");
                workers.steering = true;
            }
        }
        Ok(SendGuard {
            submission: self.clone(),
            operation,
        })
    }

    /// Observe FIFO handoff independently from the provider's acknowledgment.
    pub(crate) fn steering_queued(&self) -> tokio::sync::watch::Receiver<bool> {
        self.steering_queued.subscribe()
    }

    /// Publish handoff only after the active turn's FIFO owns this input.
    pub(crate) fn mark_steering_queued(&self) {
        self.steering_queued.send_replace(true);
    }

    /// Publish durable native evidence; host task activation belongs to the exchange owner.
    fn notify_accepted(&self) {
        self.acceptance.send_replace(true);
    }
    pub(crate) fn acceptance(&self) -> tokio::sync::watch::Receiver<bool> {
        self.acceptance.subscribe()
    }

    /// Publish the original exchange owner's durable input append.
    pub(crate) fn mark_input_appended(&self) {
        self.input_appended.send_replace(true);
    }

    /// Observe whether the live exchange already owns the accepted text.
    pub(crate) fn input_appended(&self) -> tokio::sync::watch::Receiver<bool> {
        self.input_appended.subscribe()
    }
    /// Get the stable host identity used for correlation.
    pub fn id(&self) -> &str {
        self.id.as_str()
    }

    /// Get the validated host receipt identity used by owner observation events.
    pub(crate) fn receipt_id(&self) -> &SubmissionId {
        &self.id
    }

    /// Get the observations currently owned by this send attempt.
    pub fn record(&self) -> Result<Arc<SubmissionRecord>> {
        let record = self.record.lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("submission state lock poisoned"))?;
        Ok(Arc::clone(&record))
    }

    /// Keep the original prompt available for retry until the provider accepts this steer.
    pub(crate) async fn claim_steering(
        self: &Arc<Self>,
        root: &Path,
        scope: forge_provider_api::InvocationScope,
        attempt: SendAttemptId,
    ) -> Result<()> {
        use crate::history::{pending_messages::PendingMessage, writer::HistoryWriter};

        let record = self.record()?;
        let thread = scope.thread();
        ensure!(
            record.request.thread()? == thread && record.can_steer(&scope, &attempt),
            "steering attempt does not belong to this turn"
        );
        let (Some(_), Some(id)) = (record.prompt_id(), &record.input_message_id) else {
            return Ok(());
        };
        let session = thread.session_id().as_str();
        let message = PendingMessage::prepare_steering(
            id.clone(), session.to_owned(), &record.request.input, scope.exchange_id.as_str(),
        )?;
        let writer = HistoryWriter::for_root(root)?;
        let pending = writer.pending(session).context("steering recipient is offline")?;
        let submission = self.clone();
        tokio::task::spawn_blocking(move || -> Result<()> {
            let lease = writer.lease()?;
            ensure!(
                submission.record()?.can_steer(&scope, &attempt),
                "steering attempt changed before send"
            );
            Ok(lease.claim_pending(&pending, message)?)
        }).await?
    }

    /// Bind steering to the current attempt before the adapter can accept it.
    pub(crate) fn bind_steering_scope(
        &self,
        attempt: SendAttemptId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<()> {
        self.update(|record| {
            record.send_state.require_prepared()?;
            ensure!(
                record.attempt_id == attempt,
                "steering receipt attempt changed"
            );
            ensure!(
                record
                    .current_steering_attempt()
                    .is_none_or(|(previous, route)| {
                        previous == &scope
                            && matches!(route, forge_exchange::input::InputRoute::Steering)
                    }),
                "steering receipt invocation changed"
            );
            record.steering = Some(SteeringTarget {
                attempt,
                scope,
                route: forge_exchange::input::InputRoute::Steering,
            });
            Ok(())
        })
    }

    /// Bind a deferred input to the successor that sends it. The session state can defer input
    /// before its first native steering attempt, in which case it has no previous target.
    pub(crate) fn bind_steering_fallback(
        &self,
        attempt: SendAttemptId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<()> {
        self.update(|record| {
            record.send_state.require_prepared()?;
            ensure!(
                record.attempt_id == attempt,
                "steering fallback attempt changed"
            );
            if let Some(previous) = &record.steering {
                ensure!(
                    previous.scope.thread_id == scope.thread_id
                        && previous.scope.exchange_id == scope.exchange_id,
                    "steering fallback belongs to another exchange"
                );
            }
            record.steering = Some(SteeringTarget {
                attempt,
                scope,
                route: forge_exchange::input::InputRoute::Turn,
            });
            Ok(())
        })
    }

    /// Persists the uncertain state before polling the external send future.
    pub fn sending(&self, target: Option<RecoveryToken>) -> Result<()> {
        self.update(|record| {
            record.send_state.require_prepared()?;
            record.send_state = SubmissionStatus::Sending { target };
            Ok(())
        })
    }

    /// Acknowledge this message.
    pub fn accepted(&self, receipt: Option<RecoveryToken>) -> Result<()> {
        self.commit_acceptance(receipt, None)
    }

    /// Apply live acceptance to the exact attempt before publishing it.
    fn commit_acceptance(
        &self,
        receipt: Option<RecoveryToken>,
        attempt: Option<&SendAttemptId>,
    ) -> Result<()> {
        let mut attempt_list = self.store.attempt_list.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("send-attempt store lock poisoned")
        })?;
        let record = self.record()?;
        ensure!(
            attempt.is_none_or(|attempt| attempt == &record.attempt_id),
            super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::WrongInvocation,
            ))
        );
        if matches!(record.send_state, SubmissionStatus::Discarded) {
            return Ok(());
        }
        ensure!(
            attempt.is_none()
                || matches!(
                    record.send_state,
                    SubmissionStatus::Sending { .. } | SubmissionStatus::Accepted { .. }
                ),
            super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderErrorKind::Protocol,
            ))
        );
        if matches!(record.send_state, SubmissionStatus::Accepted { .. }) {
            drop(attempt_list);
            self.notify_accepted();
            return Ok(());
        }
        ensure!(
            !matches!(record.send_state, SubmissionStatus::Cancelled),
            "cancelled submission cannot be acknowledged"
        );
        let mut record = Arc::unwrap_or_clone(record);
        let target = match record.send_state {
            SubmissionStatus::Sending { target } => target,
            _ => None,
        };
        record.send_state = SubmissionStatus::Accepted { receipt, target };
        let published = self.store.publish(&mut attempt_list, record)?;
        drop(attempt_list);
        // The exchange that sent a Stop-retired input is already cancelled, so nothing
        // waits to act on its acceptance.
        if !published.retired_for_stop() {
            self.notify_accepted();
        }
        Ok(())
    }

    /// Keep the original attempt failure when settlement reports a secondary error.
    pub fn failed(&self, error: String) -> Result<()> {
        self.update(|record| {
            record.error.get_or_insert(error);
            Ok(())
        })
    }

    /// Retire the live attempt and preserve positive evidence of pre-handoff cancellation.
    pub(crate) fn retire_for_stop(&self) -> Result<SubmissionRecord> {
        self.update(|record| {
            match record.send_state {
                SubmissionStatus::Prepared => {
                    record.send_state = SubmissionStatus::Cancelled;
                    record.retirement = Some(RetirementIntent::ReturnAfterStop);
                }

                SubmissionStatus::Sending { .. } => {
                    record.send_state = SubmissionStatus::Discarded;
                    record.retirement = Some(RetirementIntent::StoppedAfterHandoff);
                }
                SubmissionStatus::Accepted { .. }
                | SubmissionStatus::Cancelled
                | SubmissionStatus::Discarded => {}
            }
            Ok(record.clone())
        })
    }

    /// Fence a definitely unsent steer without changing a receipt that crossed dispatch.
    pub(crate) fn retire_for_steering_transfer(&self) -> Result<()> {
        self.update(|record| {
            match record.send_state {
                SubmissionStatus::Prepared => {
                    record.send_state = SubmissionStatus::Cancelled;
                    record.retirement = Some(RetirementIntent::ReturnAfterStop);
                }
                SubmissionStatus::Cancelled => {}
                SubmissionStatus::Sending { .. }
                | SubmissionStatus::Accepted { .. }
                | SubmissionStatus::Discarded => {
                    crate::error::bail!("steering receipt is not definitely unsent")
                }
            }
            Ok(())
        })
    }

    /// Excludes explicitly cancelled input from automatic recovery.
    pub fn cancel(&self) -> Result<()> {
        self.retire_prepared().map(drop).map_err(Into::into)
    }

    /// Fence dispatch and return its evidence under the attempt lock.
    pub(crate) fn retire_prepared(
        &self,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.retire_attempt(None, None)
    }

    /// Retire an unsent receipt so the live owner can return the draft to its queue.
    pub(crate) fn retire_prepared_for_queue(
        &self,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.retire_attempt(None, Some(RetirementIntent::ReturnToQueue))
    }

    /// Prevent only the exact registered send attempt without cancelling a successor attempt.
    pub(crate) fn retire_prepared_attempt(
        &self,
        attempt: &SendAttemptId,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.retire_attempt(Some(attempt), None)
    }

    /// Fence an unsent opening before Stop commits retraction and returns the draft.
    pub(crate) fn retire_prepared_for_restoration(
        &self,
        attempt: &SendAttemptId,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.retire_attempt(Some(attempt), Some(RetirementIntent::RestoreDraftAfterStop))
    }

    /// Validate attempt authority and retire it under the same lock.
    fn retire_attempt(
        &self,
        attempt: Option<&SendAttemptId>,
        intent: Option<RetirementIntent>,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.update(|record| {
            ensure!(
                attempt.is_none_or(|attempt| attempt == &record.attempt_id),
                super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderErrorKind::WrongInvocation,
                ))
            );
            Ok(match record.send_state {
                SubmissionStatus::Prepared | SubmissionStatus::Cancelled => {
                    record.send_state = SubmissionStatus::Cancelled;
                    record.retirement = intent.or(record.retirement);
                    SubmissionRetirement::Cancelled
                }
                // A discarded record keeps its uncertainty; retirement never authorizes replay.
                SubmissionStatus::Sending { .. } | SubmissionStatus::Discarded => {
                    SubmissionRetirement::Sending
                }
                SubmissionStatus::Accepted { .. } => SubmissionRetirement::Accepted,
            })
        })
        .map_err(submission_error)
    }

    /// Commit a receipt change and expose its result only after durable publication.
    fn update<Output>(
        &self,
        change: impl FnOnce(&mut SubmissionRecord) -> Result<Output>,
    ) -> Result<Output> {
        let mut attempt_list = self.store.attempt_list.lock().map_err(|_| {
            crate::error::HarnessError::Poisoned("send-attempt store lock poisoned")
        })?;
        let mut record = Arc::unwrap_or_clone(self.record()?);
        let output = change(&mut record)?;
        self.store.publish(&mut attempt_list, record)?;
        drop(attempt_list);
        Ok(output)
    }
}

#[async_trait::async_trait]
impl forge_provider_api::submission::InputReceipt for SendAttempt {
    /// Get the stable logical input independently of this attempt's delivery identity.
    fn id(&self) -> &SubmissionId {
        self.submission.receipt_id()
    }

    /// Get the attempt ID captured before sending the input.
    fn attempt_id(&self) -> Result<SendAttemptId, super::ProviderError> {
        Ok(self.attempt_id.clone())
    }

    /// Mark this attempt as sending only while the input is still prepared.
    async fn record_sending(
        self: Arc<Self>,
        token: Option<RecoveryToken>,
    ) -> Result<(), super::ProviderError> {
        self.submission
            .update(|record| {
                ensure!(
                    record.attempt_id == self.attempt_id,
                    super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderErrorKind::WrongInvocation,
                    ))
                );
                record.send_state.require_prepared()?;
                record.send_state = SubmissionStatus::Sending { target: token };
                Ok(())
            })
            .map_err(submission_error)
    }

    /// Acknowledge this exact attempt.
    async fn record_accepted(
        self: Arc<Self>,
        receipt: Option<RecoveryToken>,
    ) -> Result<(), super::ProviderError> {
        self.submission
            .commit_acceptance(receipt, Some(&self.attempt_id))
            .map_err(uncertain_submission_error)
    }

    /// Allocate a new attempt ID so a retry cannot receive replies from this send.
    async fn record_rejected(
        self: Arc<Self>,
        reason: super::ProviderError,
    ) -> Result<(), super::ProviderError> {
        self.submission
            .update(|record| {
                ensure!(
                    record.attempt_id == self.attempt_id
                        && matches!(
                            record.send_state,
                            SubmissionStatus::Prepared | SubmissionStatus::Sending { .. }
                        ),
                    "receipt no longer owns rejectable input"
                );
                record.send_state = SubmissionStatus::Prepared;
                record.attempt_id = SendAttemptId::new(uuid::Uuid::new_v4().to_string())?;
                record.error = Some(reason.to_string());
                Ok(())
            })
            .map_err(submission_error)
    }

    /// Retain uncertainty without allowing an old worker to overwrite a replacement attempt.
    async fn record_failure(
        self: Arc<Self>,
        reason: super::ProviderError,
    ) -> Result<(), super::ProviderError> {
        self.submission
            .update(|record| {
                ensure!(
                    record.attempt_id == self.attempt_id,
                    super::ProviderError::from(forge_provider_api::ProviderOperationError::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderErrorKind::WrongInvocation,
                    ))
                );
                record.error = Some(reason.to_string());
                Ok(())
            })
            .map_err(uncertain_submission_error)
    }
}

/// Preserve normalized receipt failures at the persistence boundary.
pub(crate) fn submission_error(error: crate::error::HarnessError) -> super::ProviderError {
    if let Some(provider_error) = match error.kind() {
        crate::error::HarnessError::ProviderError(provider_error) => {
            Some((**provider_error).clone())
        }
        _ => None,
    } {
        return provider_error.with_source(error);
    }
    let failure = if matches!(
        error.kind(),
        crate::error::HarnessError::ThreadIdentityError(_)
    ) {
        forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderErrorKind::Protocol,
        )
    } else {
        forge_provider_api::ProviderOperationError::new(
            forge_provider_api::ProviderOperation::TurnStart,
            forge_provider_api::ProviderErrorKind::Persistence,
        )
        .at_phase(
            forge_provider_api::ProviderPhase::Persistence,
            forge_provider_api::FailureDisposition::Unchanged,
        )
    };
    super::ProviderError::from_failure(failure, None).with_source(error)
}

/// Preserve accepted-or-uncertain delivery when recording its evidence fails after native effects.
fn uncertain_submission_error(error: crate::error::HarnessError) -> super::ProviderError {
    use forge_provider_api::{
        FailureDisposition, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
        ProviderPhase,
    };

    let uncertain = |failure: ProviderOperationError| {
        failure
            .for_operation(ProviderOperation::TurnStart)
            .at_phase(ProviderPhase::Persistence, FailureDisposition::Uncertain)
    };
    let persistence = || {
        ProviderError::from(uncertain(ProviderOperationError::new(
            ProviderOperation::TurnStart,
            ProviderErrorKind::Persistence,
        )))
    };
    if let Some(provider_error) = match error.kind() {
        crate::error::HarnessError::ProviderError(provider_error) => {
            Some((**provider_error).clone())
        }
        _ => None,
    } {
        return match provider_error {
            ProviderError::Failure {
                failure, message, ..
            } => ProviderError::from_failure(uncertain(failure), message).with_source(error),
            provider_error => ProviderError::Combined {
                primary: Box::new(persistence()),
                secondary: vec![provider_error.with_source(error)],
            },
        };
    }
    persistence().with_source(error)
}
