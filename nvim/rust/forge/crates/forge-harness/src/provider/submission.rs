use crate::provider::ScopeOwner;
use std::{
    collections::HashMap,
    path::{Path, PathBuf},
    sync::{Arc, Mutex, OnceLock, Weak},
};

use anyhow::{Context, Result, ensure};
use serde::Serialize;
use serde_json::json;

use super::ProviderRequest;
use super::contract::SubmissionInvocation;
use crate::trace::TraceStore;
use forge_provider_api::{DeliveryAttemptId, RecoveryToken, SubmissionId};

#[derive(Clone, Debug, PartialEq, Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
/// Live handoff evidence for one provider send.
pub enum SendAttemptState {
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

impl SendAttemptState {
    /// Require unsent input while preserving cancellation and previous delivery evidence.
    fn require_prepared(&self) -> Result<(), super::ProviderError> {
        match self {
            Self::Prepared => Ok(()),
            Self::Cancelled | Self::Discarded => Err(super::ProviderError::Cancelled),
            Self::Sending { .. } => Err(super::ProviderError::MutationUnconfirmed),
            Self::Accepted { .. } => Err(super::ProviderError::Failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::WrongInvocation,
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
    /// Native acceptance proves delivery.
    Accepted,
}

#[derive(Serialize)]
#[serde(rename_all = "snake_case")]
enum SubmissionPhase {
    Prepared,
    Sending,
    Accepted,
    Cancelled,
    Discarded,
}

impl From<&SendAttemptState> for SubmissionPhase {
    fn from(state: &SendAttemptState) -> Self {
        match state {
            SendAttemptState::Prepared => Self::Prepared,
            SendAttemptState::Sending { .. } => Self::Sending,
            SendAttemptState::Accepted { .. } => Self::Accepted,
            SendAttemptState::Cancelled => Self::Cancelled,
            SendAttemptState::Discarded => Self::Discarded,
        }
    }
}

#[derive(Clone, Debug, Serialize)]
/// Live request and handoff evidence for one input identity.
pub struct SubmissionRecord {
    /// Identity for the current native send attempt.
    pub(crate) attempt_id: DeliveryAttemptId,
    /// Distinguish Harness recovery instructions from original user input.
    origin: JournalOrigin,
    #[serde(default)]
    pub input_message_id: Option<String>,
    /// Exact task observation authority captured before this input can dispatch.
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub(crate) task_receipt: Option<crate::task::TaskReceiptPermit>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    steering: Option<SteeringReceiptTarget>,
    #[serde(skip)]
    turn: Option<AdmittedTurnTarget>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    retirement: Option<RetirementIntent>,
    /// Host-generated UUID, also used for native input correlation.
    pub id: String,
    /// Original request, including typed input and durable attachment references.
    pub request: ProviderRequest,
    /// Current delivery evidence.
    pub delivery: SendAttemptState,
    /// Earlier undelivered input included in this native message.
    pub included: Vec<String>,
    /// Concrete failure reported by the send owner.
    pub error: Option<String>,
}

impl SubmissionRecord {
    /// Get whether this attempt came from explicit user input.
    pub(crate) fn is_user_input(&self) -> bool {
        matches!(self.origin, JournalOrigin::User)
    }

    /// Get the exchange invocation that received this delivery attempt.
    pub(crate) fn steering_target(
        &self,
    ) -> Option<(
        &forge_provider_api::InvocationScope,
        super::session_execution::AcceptedInputDelivery,
    )> {
        self.steering
            .as_ref()
            .filter(|target| target.attempt == self.attempt_id)
            .map(|target| (&target.scope, target.delivery))
    }

    /// Get the ordinary turn admitted for this live send attempt.
    pub(crate) fn turn_scope(&self) -> Option<&forge_provider_api::InvocationScope> {
        self.turn
            .as_ref()
            .filter(|target| target.attempt == self.attempt_id)
            .map(|target| &target.scope)
    }

    /// Get whether the receipt originated in the steering lane before its current attempt.
    pub(crate) fn has_steering_target(&self) -> bool {
        self.steering.is_some()
    }

    /// Get the retained admission addressed by this live steering attempt.
    pub(crate) fn steering_admission_event_id(&self) -> Option<i64> {
        self.steering
            .as_ref()
            .filter(|target| target.attempt == self.attempt_id)
            .and_then(|target| target.admission_event_id)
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
#[derive(Clone, Copy, Debug, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
enum RetirementIntent {
    ReturnToQueue,
    ReturnAfterStop,
    StoppedAfterHandoff,
    RestoreDraftAfterStop,
}

/// Bind steering evidence to the invocation and attempt whose transcript can record it.
#[derive(Clone, Debug, Serialize)]
struct SteeringReceiptTarget {
    attempt: DeliveryAttemptId,
    scope: forge_provider_api::InvocationScope,
    delivery: super::session_execution::AcceptedInputDelivery,
    #[serde(skip)]
    admission_event_id: Option<i64>,
}

#[derive(Clone, Debug)]
struct AdmittedTurnTarget {
    attempt: DeliveryAttemptId,
    scope: forge_provider_api::InvocationScope,
}

/// Preserve the author of a logical input independently of its native delivery attempt.
#[derive(Clone, Debug, Serialize)]
#[serde(rename_all = "snake_case")]
enum JournalOrigin {
    User,
    HostContinuation,
}

#[derive(Clone, Copy)]
enum PreparationIdentity {
    Unidentified,
    Task,
    Question,
    EditableInput,
}

/// Bind native receipt identity to the host input whose content must survive retries.
pub(crate) enum SubmissionOrigin {
    /// Editable queued input; changed content may replace only a provably unsent receipt.
    QueuedInput(crate::exchange::command::InputId),
    /// Task-owned input with immutable content at its stable task input identity.
    TaskInput(crate::task::TaskInputId),
    /// Question-owned input keeps its stable identity through provider receipt recovery.
    QuestionInput(crate::exchange::command::InputId),
}

/// Live send attempts for a host. History records the admitted workflow input.
pub(crate) struct SubmissionStore {
    attempt_list: Mutex<Vec<LiveAttempt>>,
    live: Mutex<HashMap<String, Weak<Submission>>>,
    trace: Arc<TraceStore>,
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
        let submission = self.prepare(request, provider)?;
        submission.update(|record| {
            record.origin = JournalOrigin::HostContinuation;
            Ok(())
        })?;
        Ok(submission)
    }
    pub(crate) fn submission(self: &Arc<Self>, id: &str) -> Result<Arc<Submission>> {
        if let Some(submission) = self
            .live
            .lock()
            .map_err(|_| anyhow::anyhow!("submission registry lock poisoned"))?
            .get(id)
            .and_then(Weak::upgrade)
        {
            return Ok(submission);
        }
        let attempt_list = self
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        let mut live = self
            .live
            .lock()
            .map_err(|_| anyhow::anyhow!("submission registry lock poisoned"))?;
        if let Some(submission) = live.get(id).and_then(Weak::upgrade) {
            return Ok(submission);
        }
        let record = attempt_list
            .iter()
            .find(|attempt| attempt.record.id == id)
            .map(|attempt| attempt.record.clone())
            .context("send attempt is no longer live")?;
        let accepted = matches!(record.delivery, SendAttemptState::Accepted { .. });
        let submission = Arc::new(Submission {
            store: self.clone(),
            id: id.into(),
            receipt_id: SubmissionId::try_from(id.to_owned())?,
            record: Mutex::new(record),
            acceptance: tokio::sync::watch::channel(accepted).0,
            input_presented: tokio::sync::watch::channel(false).0,
            steering_queued: tokio::sync::watch::channel(false).0,
            dispatch_observer: Mutex::new(None),
            dispatch: Mutex::new(None),
        });
        live.retain(|_, entry| entry.strong_count() > 0);
        live.insert(id.to_owned(), Arc::downgrade(&submission));
        Ok(submission)
    }
    /// Get the host process’s send-attempt registry for this history root.
    pub fn open(root: &Path, trace: Arc<TraceStore>) -> Result<Arc<Self>> {
        static STORE: OnceLock<Mutex<HashMap<PathBuf, Weak<SubmissionStore>>>> = OnceLock::new();
        std::fs::create_dir_all(root)?;
        let key = std::fs::canonicalize(root)?;
        let mut store = STORE
            .get_or_init(Default::default)
            .lock()
            .map_err(|_| anyhow::anyhow!("submission store registry lock poisoned"))?;
        store.retain(|_, entry| entry.strong_count() > 0);
        if let Some(existing) = store.get(&key).and_then(Weak::upgrade) {
            return Ok(existing);
        }
        let created = Arc::new(Self {
            attempt_list: Mutex::new(Vec::new()),
            live: Mutex::new(HashMap::new()),
            trace,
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
            .map_err(|_| anyhow::anyhow!("submission registry lock poisoned"))?
            .get(&record.id)
            .and_then(Weak::upgrade)
        {
            *submission
                .record
                .lock()
                .map_err(|_| anyhow::anyhow!("submission state lock poisoned"))? =
                Arc::clone(&record);
        }
        Ok(record)
    }

    /// Saves the original input before host admission or provider preparation.
    pub fn prepare(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
    ) -> Result<Arc<Submission>> {
        self.prepare_identified(request, provider, None)
    }

    fn prepare_identified(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
        input_message_id: Option<String>,
    ) -> Result<Arc<Submission>> {
        self.prepare_record(
            request,
            provider,
            input_message_id,
            PreparationIdentity::Unidentified,
        )
    }

    fn prepare_record(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
        input_message_id: Option<String>,
        identity: PreparationIdentity,
    ) -> Result<Arc<Submission>> {
        let record = SubmissionRecord {
            attempt_id: DeliveryAttemptId::new(uuid::Uuid::new_v4().to_string())?,
            origin: if matches!(identity, PreparationIdentity::Question) {
                JournalOrigin::HostContinuation
            } else {
                JournalOrigin::User
            },
            input_message_id,
            task_receipt: None,
            steering: None,
            turn: None,
            retirement: None,
            id: uuid::Uuid::new_v4().to_string(),
            request: request.invocation_snapshot(),
            delivery: SendAttemptState::Prepared,
            included: Vec::new(),
            error: None,
        };
        let runtime = request.runtime_key()?;
        let mut attempt_list = self
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        if !matches!(identity, PreparationIdentity::Unidentified)
            && let Some(input_id) = &record.input_message_id
            && let Some(attempt) = attempt_list.iter().rev().find(|attempt| {
                attempt.record.input_message_id.as_ref() == Some(input_id)
                    && attempt
                        .record
                        .request
                        .runtime_key()
                        .is_ok_and(|key| key == runtime)
            })
        {
            let mut existing = attempt.record.as_ref().clone();
            ensure!(
                attempt.provider == provider,
                super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                ))
            );
            let editable = matches!(identity, PreparationIdentity::EditableInput);
            let fresh_retry = editable && existing.error.is_some();
            if !fresh_retry && existing.request.input != request.input {
                ensure!(
                    editable
                        && matches!(
                            existing.delivery,
                            SendAttemptState::Prepared | SendAttemptState::Cancelled
                        ),
                    super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                        forge_provider_api::ProviderOperation::TurnStart,
                        forge_provider_api::ProviderFailureKind::Protocol,
                    ))
                );
                existing.delivery = SendAttemptState::Cancelled;
                self.publish(&mut attempt_list, existing)?;
            } else if !fresh_retry {
                let id = existing.id.clone();
                if existing.delivery == SendAttemptState::Cancelled {
                    existing.delivery = SendAttemptState::Prepared;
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
        self.log(&record);
        let submission = Arc::new(Submission {
            store: self.clone(),
            id: record.id.clone(),
            receipt_id: SubmissionId::try_from(record.id.clone())?,
            record: Mutex::new(record),
            acceptance: tokio::sync::watch::channel(false).0,
            input_presented: tokio::sync::watch::channel(false).0,
            steering_queued: tokio::sync::watch::channel(false).0,
            dispatch_observer: Mutex::new(None),
            dispatch: Mutex::new(None),
        });
        let mut live = self
            .live
            .lock()
            .map_err(|_| anyhow::anyhow!("submission registry lock poisoned"))?;
        live.retain(|_, entry| entry.strong_count() > 0);
        live.insert(submission.id.clone(), Arc::downgrade(&submission));
        drop(live);
        drop(attempt_list);
        Ok(submission)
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
            .map(|record| record.request.input))
    }

    pub(crate) fn latest_input_record(
        &self,
        session_id: &str,
        input_message_id: &str,
    ) -> Result<Option<SubmissionRecord>> {
        let attempt_list = self
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        Ok(attempt_list
            .iter()
            .rev()
            .map(|attempt| attempt.record.as_ref())
            .find(|record| {
                record.input_message_id.as_deref() == Some(input_message_id)
                    && record.request.harness_session_id == session_id
            })
            .cloned())
    }

    /// List unfinished attempts in admission order.
    #[cfg(test)]
    pub fn pending(
        &self,
        request: &ProviderRequest,
        provider: super::ProviderId,
        before: Option<&str>,
    ) -> Result<Vec<SubmissionRecord>> {
        let attempt_list = self
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        let runtime = request.runtime_key()?;
        attempt_list
            .iter()
            .take_while(|attempt| Some(attempt.record.id.as_str()) != before)
            .filter(|attempt| {
                matches!(
                    attempt.record.delivery,
                    SendAttemptState::Prepared | SendAttemptState::Sending { .. }
                ) && attempt.provider == provider
                    && attempt
                        .record
                        .request
                        .runtime_key()
                        .is_ok_and(|key| key == runtime)
            })
            .map(|attempt| Ok(attempt.record.as_ref().clone()))
            .collect()
    }

    /// Persist identified input with the actual invocation preferences selected by its owner.
    pub(crate) fn prepare_input_request(
        self: &Arc<Self>,
        request: &ProviderRequest,
        provider: super::ProviderId,
        origin: SubmissionOrigin,
    ) -> std::result::Result<Arc<Submission>, super::ProviderError> {
        let (input_message_id, identity) = match origin {
            SubmissionOrigin::QueuedInput(id) => {
                (Some(id.as_str().into()), PreparationIdentity::EditableInput)
            }
            SubmissionOrigin::TaskInput(id) => {
                (Some(id.as_str().into()), PreparationIdentity::Task)
            }
            SubmissionOrigin::QuestionInput(id) => {
                (Some(id.as_str().into()), PreparationIdentity::Question)
            }
        };
        self.prepare_record(request, provider, input_message_id, identity)
            .map_err(journal_failure)
    }

    /// Capture a complete invocation snapshot under the live send owner.
    pub(crate) async fn persist_input_request(
        self: &Arc<Self>,
        request: ProviderRequest,
        provider: super::ProviderId,
        origin: SubmissionOrigin,
    ) -> std::result::Result<Arc<Submission>, super::ProviderError> {
        self.prepare_input_request(&request, provider, origin)
    }

    /// Construct legacy catalog-only steering receipts for journal and transport fixtures.
    #[cfg(test)]
    pub(crate) fn prepare_steering(
        self: &Arc<Self>,
        catalog: &super::ProviderCatalogRequest,
        input: super::ProviderInput,
        provider: super::ProviderId,
    ) -> Result<Arc<Submission>> {
        self.prepare_input(catalog, input, provider, None)
    }

    /// Construct catalog-only input for fixtures that do not select an invocation profile.
    #[cfg(test)]
    pub(crate) fn prepare_input(
        self: &Arc<Self>,
        catalog: &super::ProviderCatalogRequest,
        input: super::ProviderInput,
        provider: super::ProviderId,
        input_message_id: Option<String>,
    ) -> Result<Arc<Submission>> {
        self.prepare_record(
            &Self::input_request(catalog, input),
            provider,
            input_message_id,
            PreparationIdentity::EditableInput,
        )
    }

    /// Construct catalog-only task receipts for existing recovery fixtures.
    #[cfg(test)]
    pub(crate) fn prepare_task_input(
        self: &Arc<Self>,
        catalog: &super::ProviderCatalogRequest,
        input: super::ProviderInput,
        provider: super::ProviderId,
        id: &crate::task::TaskInputId,
    ) -> Result<Arc<Submission>> {
        self.prepare_record(
            &Self::input_request(catalog, input),
            provider,
            Some(id.as_str().into()),
            PreparationIdentity::Task,
        )
    }

    /// Build a test request without adding invocation choices to discovery contracts.
    #[cfg(test)]
    fn input_request(
        catalog: &super::ProviderCatalogRequest,
        input: super::ProviderInput,
    ) -> ProviderRequest {
        ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: catalog.execution_owner.clone(),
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
            acknowledged_child_reports: Vec::new(),
            child_report_delivery_ids: Vec::new(),
            recovered_input: Default::default(),
            control_context: None,
            child_agent: None,
        }
    }

    fn log(&self, record: &SubmissionRecord) {
        self.trace.record(
            &record.request.harness_session_id,
            "provider.submission",
            json!({
                "submission_id": record.id, "attempt_id": record.attempt_id, "owner": record.request.execution_owner,
                "delivery": SubmissionPhase::from(&record.delivery), "included": record.included, "error": record.error,
            }),
        );
    }
}

impl std::fmt::Debug for SubmissionStore {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("SubmissionStore")
            .finish_non_exhaustive()
    }
}

#[derive(Debug)]
/// Adapter-owned capability to commit one submission's delivery evidence.
pub struct Submission {
    store: Arc<SubmissionStore>,
    id: String,
    receipt_id: SubmissionId,
    record: Mutex<Arc<SubmissionRecord>>,
    acceptance: tokio::sync::watch::Sender<bool>,
    input_presented: tokio::sync::watch::Sender<bool>,
    steering_queued: tokio::sync::watch::Sender<bool>,
    dispatch_observer: Mutex<Option<forge_provider_api::submission::DispatchObserver>>,
    dispatch: Mutex<Option<SubmissionDispatch>>,
}

/// Bind native receipt callbacks to the immutable attempt captured before dispatch.
struct AttemptReceipt {
    submission: Arc<Submission>,
    attempt_id: DeliveryAttemptId,
}

/// Distinguish the worker retaining input from its independently owned native prompt.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum SubmissionDispatch {
    Prompt,
    Steering,
    SteeringPrompt,
}

/// Identify the lifetime released by one dispatch guard.
#[derive(Clone, Copy)]
enum DispatchOperation {
    Prompt,
    Steering,
}

/// Retain a live dispatch without changing its durable delivery evidence.
pub(crate) struct SubmissionFlight {
    submission: Arc<Submission>,
    operation: DispatchOperation,
}

impl Drop for SubmissionFlight {
    fn drop(&mut self) {
        let mut dispatch = self
            .submission
            .dispatch
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        *dispatch = match (*dispatch, self.operation) {
            (Some(SubmissionDispatch::SteeringPrompt), DispatchOperation::Prompt) => {
                Some(SubmissionDispatch::Steering)
            }
            (Some(SubmissionDispatch::SteeringPrompt), DispatchOperation::Steering) => {
                Some(SubmissionDispatch::Prompt)
            }
            (Some(SubmissionDispatch::Prompt), DispatchOperation::Prompt)
            | (Some(SubmissionDispatch::Steering), DispatchOperation::Steering) => None,
            (None, DispatchOperation::Prompt | DispatchOperation::Steering) => None,
            (Some(SubmissionDispatch::Prompt), DispatchOperation::Steering) => {
                Some(SubmissionDispatch::Prompt)
            }
            (Some(SubmissionDispatch::Steering), DispatchOperation::Prompt) => {
                Some(SubmissionDispatch::Steering)
            }
        };
    }
}

impl Submission {
    /// Capture receipt authority which cannot acknowledge or reject a later delivery attempt.
    pub(crate) fn receipt_for_attempt(
        self: &Arc<Self>,
    ) -> Result<Arc<dyn forge_provider_api::submission::InputReceipt>, super::ProviderError> {
        let attempt_id = self.record().map_err(journal_failure)?.attempt_id;
        Ok(Arc::new(AttemptReceipt {
            submission: self.clone(),
            attempt_id,
        }))
    }
    /// Bind receipt authority once while native delivery is still provably unstarted.
    pub(crate) fn bind_task_receipt(&self, permit: crate::task::TaskReceiptPermit) -> Result<()> {
        self.update(|record| {
            if let Some(existing) = &record.task_receipt {
                ensure!(
                    existing == &permit,
                    "submission task receipt authority changed"
                );
                return Ok(());
            }
            ensure!(
                record.delivery == SendAttemptState::Prepared,
                "task receipt authority must be bound before dispatch"
            );
            record.task_receipt = Some(permit);
            Ok(())
        })
    }

    /// Commit final invocation preferences while delivery is still provably prepared.
    /// Preserve the original input used for journal identity and never retain live capabilities.
    pub(crate) fn seal_request(
        &self,
        invocation: SubmissionInvocation,
    ) -> std::result::Result<(), super::ProviderError> {
        self.update(move |record| {
            ensure!(
                invocation.matches_request(&record.request)?,
                super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                ))
            );
            match &record.delivery {
                SendAttemptState::Prepared => {}
                SendAttemptState::Sending { .. } => {
                    return Err(super::ProviderError::MutationUnconfirmed.into());
                }
                SendAttemptState::Accepted { .. } => {
                    return Err(super::ProviderError::Failure(
                        forge_provider_api::ProviderFailure::new(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::Rejected,
                        ),
                    )
                    .into());
                }
                SendAttemptState::Cancelled | SendAttemptState::Discarded => {
                    return Err(super::ProviderError::Cancelled.into());
                }
            }
            invocation.apply_to(&mut record.request);
            Ok(())
        })
        .map_err(journal_failure)
    }

    /// Install a scoped handoff observer without changing durable delivery evidence.
    /// Restoring accepted input never manufactures a live dispatch confirmation.
    pub(crate) fn prepare_dispatch(
        &self,
        tracker: &forge_provider_api::submission::DispatchTracker,
        binding: forge_provider_api::BindingId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<forge_provider_api::submission::DispatchReporter, forge_provider_api::ProviderError>
    {
        let invalid = || {
            forge_provider_api::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Protocol,
            ))
        };
        let record = self.record().map_err(|_| invalid())?;
        if record.request.owner()? != scope.owner() {
            return Err(invalid());
        }
        let reporter = tracker
            .track_input(binding, scope, self.receipt_id.clone(), record.attempt_id)
            .map_err(|_| invalid())?;
        *self.dispatch_observer.lock().map_err(|_| invalid())? = Some(tracker.observer());
        Ok(reporter)
    }

    /// Own this live steering attempt without authorizing replay of uncertain input.
    pub(crate) fn begin_steering(self: &Arc<Self>) -> Result<SubmissionFlight> {
        let flight = self.begin_dispatch(DispatchOperation::Steering)?;
        self.steering_queued.send_replace(false);
        Ok(flight)
    }

    /// Retain a pending prompt response as live work without inventing acceptance.
    pub(crate) fn begin_prompt(self: &Arc<Self>) -> Result<SubmissionFlight> {
        self.begin_dispatch(DispatchOperation::Prompt)
    }

    /// Admit one operation under the journal's write gate before its first native write.
    fn begin_dispatch(self: &Arc<Self>, operation: DispatchOperation) -> Result<SubmissionFlight> {
        let _attempt_list = self
            .store
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        self.record()?.delivery.require_prepared()?;
        let mut dispatch = self
            .dispatch
            .lock()
            .map_err(|_| anyhow::anyhow!("submission dispatch lock poisoned"))?;
        *dispatch = Some(match (*dispatch, operation) {
            (None, DispatchOperation::Prompt) => SubmissionDispatch::Prompt,
            (None, DispatchOperation::Steering) => SubmissionDispatch::Steering,
            (Some(SubmissionDispatch::Steering), DispatchOperation::Prompt) => {
                SubmissionDispatch::SteeringPrompt
            }
            (
                Some(SubmissionDispatch::Prompt | SubmissionDispatch::SteeringPrompt),
                DispatchOperation::Prompt,
            )
            | (
                Some(
                    SubmissionDispatch::Prompt
                    | SubmissionDispatch::Steering
                    | SubmissionDispatch::SteeringPrompt,
                ),
                DispatchOperation::Steering,
            ) => anyhow::bail!("input already has a dispatch worker"),
        });
        Ok(SubmissionFlight {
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
    pub(crate) fn mark_input_presented(&self) {
        self.input_presented.send_replace(true);
    }

    /// Observe whether the live exchange already owns the accepted text.
    pub(crate) fn input_presentation(&self) -> tokio::sync::watch::Receiver<bool> {
        self.input_presented.subscribe()
    }
    /// Returns the stable host identity used for correlation, never a deduplication promise.
    pub fn id(&self) -> &str {
        &self.id
    }

    /// Get the validated host receipt identity used by owner observation events.
    pub(crate) fn receipt_id(&self) -> &SubmissionId {
        &self.receipt_id
    }

    /// Get the observations currently owned by this send attempt.
    pub fn record(&self) -> Result<SubmissionRecord> {
        Ok(self
            .record
            .lock()
            .map_err(|_| anyhow::anyhow!("submission state lock poisoned"))?
            .as_ref()
            .clone())
    }

    /// Load the original IDs and delivery attempts of every journaled input grouped into this request.
    pub(crate) fn included_inputs(
        &self,
    ) -> Result<Vec<forge_provider_api::CoveredInput>, super::ProviderError> {
        let record = self.record().map_err(journal_failure)?;
        let owner = record.request.owner()?;
        record
            .included
            .iter()
            .map(|id| {
                let original = self
                    .store
                    .submission(id)
                    .map_err(journal_failure)?
                    .record()
                    .map_err(journal_failure)?;
                if original.id != *id || original.request.owner()? != owner {
                    return Err(super::ProviderError::Observation(
                        forge_provider_api::ObservationFailure::ownership_conflict(),
                    ));
                }
                Ok(forge_provider_api::CoveredInput::new(
                    original.id.try_into()?,
                    original.attempt_id,
                ))
            })
            .collect()
    }

    /// Apply an attempt observation before the worker proceeds past handoff.
    pub(crate) async fn persist(
        self: &Arc<Self>,
        operation: impl FnOnce(&Self) -> Result<()> + Send + 'static,
    ) -> Result<()> {
        operation(self)
    }

    /// Bind an ordinary send to the committed turn before native dispatch.
    pub(crate) fn bind_turn_scope(
        &self,
        attempt: DeliveryAttemptId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<()> {
        self.update(|record| {
            record.delivery.require_prepared()?;
            ensure!(
                record.attempt_id == attempt
                    && record.request.owner()? == scope.owner()
                    && record
                        .turn_scope()
                        .is_none_or(|previous| previous == &scope),
                "send attempt changed its admitted turn"
            );
            record.turn = Some(AdmittedTurnTarget { attempt, scope });
            Ok(())
        })
    }

    /// Commit recovery authority before the adapter can record acceptance.
    pub(crate) fn bind_steering_scope(
        &self,
        attempt: DeliveryAttemptId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<()> {
        self.update(|record| {
            record.delivery.require_prepared()?;
            ensure!(
                record.attempt_id == attempt,
                "steering receipt attempt changed"
            );
            ensure!(
                record.steering_target().is_none_or(|(previous, delivery)| {
                    previous == &scope
                        && matches!(
                            delivery,
                            super::session_execution::AcceptedInputDelivery::Steering
                        )
                }),
                "steering receipt invocation changed"
            );
            let admission_event_id = record.steering_admission_event_id();
            record.steering = Some(SteeringReceiptTarget {
                attempt,
                scope,
                delivery: super::session_execution::AcceptedInputDelivery::Steering,
                admission_event_id,
            });
            Ok(())
        })
    }

    /// Bind the committed admission before the adapter observes the native steer.
    pub(crate) fn bind_steering_admission(
        &self,
        attempt: &DeliveryAttemptId,
        admission_event_id: i64,
    ) -> Result<()> {
        self.update(|record| {
            record.delivery.require_prepared()?;
            let target = record
                .steering
                .as_mut()
                .context("steering admission lost its turn")?;
            ensure!(
                &record.attempt_id == attempt
                    && &target.attempt == attempt
                    && target.delivery == super::session_execution::AcceptedInputDelivery::Steering,
                "steering admission belongs to another attempt"
            );
            ensure!(
                target
                    .admission_event_id
                    .is_none_or(|event_id| event_id == admission_event_id),
                "steering attempt already owns a different admission"
            );
            target.admission_event_id = Some(admission_event_id);
            Ok(())
        })
    }

    /// Bind a deferred input to the successor that sends it. The broker can defer input
    /// before its first native steering attempt, in which case it has no previous target.
    pub(crate) fn bind_steering_fallback(
        &self,
        attempt: DeliveryAttemptId,
        scope: forge_provider_api::InvocationScope,
    ) -> Result<()> {
        self.update(|record| {
            record.delivery.require_prepared()?;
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
            record.steering = Some(SteeringReceiptTarget {
                attempt,
                scope,
                delivery: super::session_execution::AcceptedInputDelivery::TurnPrompt,
                admission_event_id: None,
            });
            Ok(())
        })
    }

    /// Persists the uncertain state before polling the external send future.
    pub fn sending(&self, target: Option<RecoveryToken>) -> Result<()> {
        self.update(|record| {
            record.delivery.require_prepared()?;
            record.delivery = SendAttemptState::Sending { target };
            Ok(())
        })
    }

    /// Atomically acknowledges this message and every earlier input it carried.
    pub fn accepted(&self, receipt: Option<RecoveryToken>) -> Result<()> {
        self.commit_acceptance(receipt, None)
    }

    /// Apply live acceptance to the exact attempt before publishing it.
    fn commit_acceptance(
        &self,
        receipt: Option<RecoveryToken>,
        attempt: Option<&DeliveryAttemptId>,
    ) -> Result<()> {
        let mut attempt_list = self
            .store
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        let mut record = self.record()?;
        ensure!(
            attempt.is_none_or(|attempt| attempt == &record.attempt_id),
            super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::WrongInvocation,
            ))
        );
        if matches!(record.delivery, SendAttemptState::Discarded) {
            return Ok(());
        }
        ensure!(
            attempt.is_none()
                || matches!(
                    record.delivery,
                    SendAttemptState::Sending { .. } | SendAttemptState::Accepted { .. }
                ),
            super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Protocol,
            ))
        );
        if matches!(record.delivery, SendAttemptState::Accepted { .. }) {
            drop(attempt_list);
            self.notify_accepted();
            return Ok(());
        }
        ensure!(
            !matches!(record.delivery, SendAttemptState::Cancelled),
            "cancelled submission cannot be acknowledged"
        );
        let target = match &record.delivery {
            SendAttemptState::Sending { target } => target.clone(),
            SendAttemptState::Accepted { target, .. } => target.clone(),
            _ => None,
        };
        record.delivery = SendAttemptState::Accepted {
            receipt: receipt.clone(),
            target: target.clone(),
        };
        let mut included = Vec::with_capacity(record.included.len());
        for id in &record.included {
            let mut earlier = attempt_list
                .iter()
                .find(|attempt| attempt.record.id == *id)
                .map(|attempt| attempt.record.as_ref().clone())
                .context("included attempt is no longer live")?;
            ensure!(
                earlier.delivery == SendAttemptState::Prepared,
                "included submission is no longer undelivered"
            );
            earlier.delivery = SendAttemptState::Accepted {
                receipt: receipt.clone(),
                target: target.clone(),
            };
            included.push(earlier);
        }
        let published = std::iter::once(record)
            .chain(included)
            .map(|record| self.store.publish(&mut attempt_list, record))
            .collect::<Result<Vec<_>>>()?;
        drop(attempt_list);
        for changed in &published {
            // The exchange that sent a Stop-retired input is already cancelled, so nothing
            // waits to act on its acceptance.
            if changed.retired_for_stop() {
                continue;
            }
            let live = self
                .store
                .live
                .lock()
                .map_err(|_| anyhow::anyhow!("submission registry lock poisoned"))?
                .get(&changed.id)
                .and_then(Weak::upgrade);
            if let Some(submission) = live {
                submission.notify_accepted();
            }
        }
        for changed in &published {
            self.store.log(changed);
        }
        Ok(())
    }

    /// Records a proven pre-admission rejection. Transport errors must never call this method.
    pub fn rejected(&self, error: String) -> Result<()> {
        self.update(|record| {
            ensure!(
                matches!(
                    record.delivery,
                    SendAttemptState::Prepared | SendAttemptState::Sending { .. }
                ),
                "accepted or cancelled submission cannot be rejected"
            );
            record.delivery = SendAttemptState::Prepared;
            record.attempt_id = DeliveryAttemptId::new(uuid::Uuid::new_v4().to_string())?;
            record.error = Some(error);
            Ok(())
        })
    }

    /// Keep the original attempt failure when settlement reports a secondary error.
    pub fn failed(&self, error: String) -> Result<()> {
        self.update(|record| {
            record.error.get_or_insert(error);
            Ok(())
        })
    }

    /// Retire uncertain input at the user's explicit request without replaying it.
    ///
    /// A `Sending` record may already be in the provider's conversation, so it becomes the
    /// terminal `Discarded` state instead of `Cancelled`, which a later preparation of the same
    /// input identity could revive. Prepared input retires to `Cancelled` as usual, and accepted
    /// or already discarded input is left unchanged.
    pub(crate) fn discard(&self) -> Result<()> {
        self.update(|record| {
            match record.delivery {
                SendAttemptState::Sending { .. } => record.delivery = SendAttemptState::Discarded,
                SendAttemptState::Prepared => record.delivery = SendAttemptState::Cancelled,
                SendAttemptState::Accepted { .. }
                | SendAttemptState::Cancelled
                | SendAttemptState::Discarded => {}
            }
            Ok(())
        })
    }

    /// Retire the live attempt and preserve positive evidence of pre-handoff cancellation.
    pub(crate) fn retire_for_stop(&self) -> Result<SubmissionRecord> {
        self.update(|record| {
            match record.delivery {
                SendAttemptState::Prepared => {
                    record.delivery = SendAttemptState::Cancelled;
                    record.retirement = Some(RetirementIntent::ReturnAfterStop);
                }

                SendAttemptState::Sending { .. } => {
                    record.delivery = SendAttemptState::Discarded;
                    record.retirement = Some(RetirementIntent::StoppedAfterHandoff);
                }
                SendAttemptState::Accepted { .. }
                | SendAttemptState::Cancelled
                | SendAttemptState::Discarded => {}
            }
            Ok(record.clone())
        })
    }

    /// Fence a definitely unsent steer without changing a receipt that crossed dispatch.
    pub(crate) fn retire_for_steering_transfer(&self) -> Result<()> {
        self.update(|record| {
            match record.delivery {
                SendAttemptState::Prepared => {
                    record.delivery = SendAttemptState::Cancelled;
                    record.retirement = Some(RetirementIntent::ReturnAfterStop);
                }
                SendAttemptState::Cancelled => {}
                SendAttemptState::Sending { .. }
                | SendAttemptState::Accepted { .. }
                | SendAttemptState::Discarded => {
                    anyhow::bail!("steering receipt is not definitely unsent")
                }
            }
            Ok(())
        })
    }

    /// Revoke a handed-off attempt when the provider has yet to observe the user's input.
    pub(crate) fn retire_unproven_for_stop(&self) -> Result<SubmissionRecord> {
        self.update(|record| {
            if matches!(record.delivery, SendAttemptState::Accepted { .. }) {
                record.delivery = SendAttemptState::Discarded;
                record.retirement = Some(RetirementIntent::StoppedAfterHandoff);
            }
            Ok(())
        })?;
        self.retire_for_stop()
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

    /// Prevent only the exact registered delivery attempt without cancelling a successor attempt.
    pub(crate) fn retire_prepared_attempt(
        &self,
        attempt: &DeliveryAttemptId,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.retire_attempt(Some(attempt), None)
    }

    /// Fence an unsent opening before Stop commits retraction and returns the draft.
    pub(crate) fn retire_prepared_for_restoration(
        &self,
        attempt: &DeliveryAttemptId,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.retire_attempt(Some(attempt), Some(RetirementIntent::RestoreDraftAfterStop))
    }

    /// Validate attempt authority and retire it under the same lock.
    fn retire_attempt(
        &self,
        attempt: Option<&DeliveryAttemptId>,
        intent: Option<RetirementIntent>,
    ) -> std::result::Result<SubmissionRetirement, super::ProviderError> {
        self.update(|record| {
            ensure!(
                attempt.is_none_or(|attempt| attempt == &record.attempt_id),
                super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnInterrupt,
                    forge_provider_api::ProviderFailureKind::WrongInvocation,
                ))
            );
            Ok(match record.delivery {
                SendAttemptState::Prepared | SendAttemptState::Cancelled => {
                    record.delivery = SendAttemptState::Cancelled;
                    record.retirement = intent.or(record.retirement);
                    SubmissionRetirement::Cancelled
                }
                // A discarded record keeps its uncertainty; retirement never authorizes replay.
                SendAttemptState::Sending { .. } | SendAttemptState::Discarded => {
                    SubmissionRetirement::Sending
                }
                SendAttemptState::Accepted { .. } => SubmissionRetirement::Accepted,
            })
        })
        .map_err(journal_failure)
    }

    /// Commit a receipt change and expose its result only after durable publication.
    fn update<Output>(
        &self,
        change: impl FnOnce(&mut SubmissionRecord) -> Result<Output>,
    ) -> Result<Output> {
        let mut attempt_list = self
            .store
            .attempt_list
            .lock()
            .map_err(|_| anyhow::anyhow!("send-attempt store lock poisoned"))?;
        let mut record = self.record()?;
        let output = change(&mut record)?;
        let record = self.store.publish(&mut attempt_list, record)?;
        drop(attempt_list);
        self.store.log(&record);
        Ok(output)
    }
}

#[cfg(test)]
#[async_trait::async_trait]
impl forge_provider_api::submission::InputReceipt for Submission {
    fn id(&self) -> &SubmissionId {
        &self.receipt_id
    }

    /// Get the journaled attempt which must match the immutable dispatch request.
    fn attempt_id(&self) -> Result<DeliveryAttemptId, forge_provider_api::ProviderError> {
        self.record()
            .map(|record| record.attempt_id)
            .map_err(journal_failure)
    }

    async fn record_sending(
        self: Arc<Self>,
        target: Option<RecoveryToken>,
    ) -> Result<(), forge_provider_api::ProviderError> {
        self.persist(move |submission| submission.sending(target))
            .await
            .map_err(journal_failure)
    }

    async fn record_accepted(
        self: Arc<Self>,
        receipt: Option<RecoveryToken>,
    ) -> Result<(), forge_provider_api::ProviderError> {
        self.persist(move |submission| submission.accepted(receipt))
            .await
            .map_err(uncertain_journal_failure)
    }

    async fn record_rejected(
        self: Arc<Self>,
        reason: forge_provider_api::ProviderError,
    ) -> Result<(), forge_provider_api::ProviderError> {
        self.persist(move |submission| submission.rejected(reason.to_string()))
            .await
            .map_err(journal_failure)
    }

    async fn record_failure(
        self: Arc<Self>,
        reason: forge_provider_api::ProviderError,
    ) -> Result<(), forge_provider_api::ProviderError> {
        self.persist(move |submission| submission.failed(reason.to_string()))
            .await
            .map_err(uncertain_journal_failure)
    }
}

#[async_trait::async_trait]
impl forge_provider_api::submission::InputReceipt for AttemptReceipt {
    /// Get the stable logical input independently of this attempt's delivery identity.
    fn id(&self) -> &SubmissionId {
        self.submission.receipt_id()
    }

    /// Get the immutable attempt captured before native preparation and dispatch.
    fn attempt_id(&self) -> Result<DeliveryAttemptId, super::ProviderError> {
        Ok(self.attempt_id.clone())
    }

    /// Persist sending only while this exact receipt still owns a prepared journal entry.
    async fn record_sending(
        self: Arc<Self>,
        token: Option<RecoveryToken>,
    ) -> Result<(), super::ProviderError> {
        let attempt_id = self.attempt_id.clone();
        self.submission
            .persist(move |submission| {
                submission.update(|record| {
                    ensure!(
                        record.attempt_id == attempt_id,
                        super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::WrongInvocation,
                        ))
                    );
                    record.delivery.require_prepared()?;
                    record.delivery = SendAttemptState::Sending { target: token };
                    Ok(())
                })
            })
            .await
            .map_err(journal_failure)
    }

    /// Atomically acknowledge this attempt and every earlier input it carried.
    async fn record_accepted(
        self: Arc<Self>,
        receipt: Option<RecoveryToken>,
    ) -> Result<(), super::ProviderError> {
        let attempt_id = self.attempt_id.clone();
        self.submission
            .persist(move |submission| submission.commit_acceptance(receipt, Some(&attempt_id)))
            .await
            .map_err(uncertain_journal_failure)
    }

    /// Rotate delivery authority only after a positive rejection for this exact attempt.
    async fn record_rejected(
        self: Arc<Self>,
        reason: super::ProviderError,
    ) -> Result<(), super::ProviderError> {
        let attempt_id = self.attempt_id.clone();
        self.submission
            .persist(move |submission| {
                submission.update(|record| {
                    ensure!(
                        record.attempt_id == attempt_id
                            && matches!(
                                record.delivery,
                                SendAttemptState::Prepared | SendAttemptState::Sending { .. }
                            ),
                        "receipt no longer owns rejectable input"
                    );
                    record.delivery = SendAttemptState::Prepared;
                    record.attempt_id = DeliveryAttemptId::new(uuid::Uuid::new_v4().to_string())?;
                    record.error = Some(reason.to_string());
                    Ok(())
                })
            })
            .await
            .map_err(journal_failure)
    }

    /// Retain uncertainty without allowing an old worker to overwrite a replacement attempt.
    async fn record_failure(
        self: Arc<Self>,
        reason: super::ProviderError,
    ) -> Result<(), super::ProviderError> {
        let attempt_id = self.attempt_id.clone();
        self.submission
            .persist(move |submission| {
                submission.update(|record| {
                    ensure!(
                        record.attempt_id == attempt_id,
                        super::ProviderError::Failure(forge_provider_api::ProviderFailure::new(
                            forge_provider_api::ProviderOperation::TurnStart,
                            forge_provider_api::ProviderFailureKind::WrongInvocation,
                        ))
                    );
                    record.error = Some(reason.to_string());
                    Ok(())
                })
            })
            .await
            .map_err(uncertain_journal_failure)
    }
}

/// Preserve normalized receipt failures at the persistence boundary.
pub(crate) fn journal_failure(error: anyhow::Error) -> super::ProviderError {
    match error.downcast::<super::ProviderError>() {
        Ok(error) => error,
        Err(error) => {
            let failure = if error.is::<crate::provider::ThreadOwnerError>() {
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Protocol,
                )
            } else {
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Persistence,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Persistence,
                    forge_provider_api::FailureDisposition::Unchanged,
                )
            };
            super::ProviderError::Failure(failure)
        }
    }
}

/// Preserve accepted-or-uncertain delivery when recording its evidence fails after native effects.
fn uncertain_journal_failure(error: anyhow::Error) -> super::ProviderError {
    match error.downcast::<super::ProviderError>() {
        Ok(super::ProviderError::Failure(failure)) => super::ProviderError::Failure(
            forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                failure.kind(),
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Persistence,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        ),
        Ok(error) => super::ProviderError::Combined {
            primary: Box::new(super::ProviderError::Failure(
                forge_provider_api::ProviderFailure::new(
                    forge_provider_api::ProviderOperation::TurnStart,
                    forge_provider_api::ProviderFailureKind::Persistence,
                )
                .at_phase(
                    forge_provider_api::ProviderPhase::Persistence,
                    forge_provider_api::FailureDisposition::Uncertain,
                ),
            )),
            secondary: vec![error],
        },
        Err(_) => super::ProviderError::Failure(
            forge_provider_api::ProviderFailure::new(
                forge_provider_api::ProviderOperation::TurnStart,
                forge_provider_api::ProviderFailureKind::Persistence,
            )
            .at_phase(
                forge_provider_api::ProviderPhase::Persistence,
                forge_provider_api::FailureDisposition::Uncertain,
            ),
        ),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::provider::{PromptMode, ProviderInput};

    fn request(text: &str) -> ProviderRequest {
        ProviderRequest {
            dispatch: forge_provider_api::submission::DispatchTracker::default(),
            execution_owner: None,
            harness_session_id: "submission-test".into(),
            workspace: "workspace".into(),
            input: ProviderInput::from_user_text(text),
            mode: PromptMode::Chat,
            model: "model".into(),
            effort: "high".into(),
            context_window: None,
            service_tier: Default::default(),
            access: Default::default(),
            approval_mode: crate::session::ApprovalMode::Ask,
            provider_session_id: None,
            submission: None,
            acknowledged_child_reports: Vec::new(),
            child_report_delivery_ids: Vec::new(),
            recovered_input: Default::default(),
            control_context: None,
            child_agent: None,
        }
    }

    #[test]
    fn failed_send_retry_gets_a_fresh_attempt() -> Result<()> {
        let root = tempfile::tempdir()?;
        let trace = Arc::new(TraceStore::open(root.path())?);
        let store = SubmissionStore::open(root.path(), trace)?;
        let provider = forge_providers::registry::default_id();
        let request = request("original prompt");
        let prepare = || {
            store.prepare_record(
                &request,
                provider.clone(),
                Some("prompt".into()),
                PreparationIdentity::EditableInput,
            )
        };
        let first = prepare()?;
        first.sending(None)?;
        first.failed("Provider send timed out".into())?;
        let second = prepare()?;
        assert_ne!(first.id(), second.id());
        assert_ne!(first.record()?.attempt_id, second.record()?.attempt_id);
        assert_eq!(second.record()?.request.input, request.input);
        assert_eq!(second.record()?.delivery, SendAttemptState::Prepared);
        Ok(())
    }

    #[test]
    fn dropping_the_host_discards_send_attempts() -> Result<()> {
        let root = tempfile::tempdir()?;
        let trace = Arc::new(TraceStore::open(root.path())?);
        let store = SubmissionStore::open(root.path(), trace.clone())?;
        let attempt = store.prepare(&request("work"), forge_providers::registry::default_id())?;
        let id = attempt.id().to_owned();
        attempt.sending(None)?;
        drop(attempt);
        drop(store);

        let replacement = SubmissionStore::open(root.path(), trace)?;
        assert!(replacement.submission(&id).is_err());
        assert!(
            !crate::storage::state::directory(root.path())
                .join("provider-submissions.sqlite3")
                .exists()
        );
        Ok(())
    }

    #[test]
    fn stopping_before_dispatch_prevents_the_send() -> Result<()> {
        let root = tempfile::tempdir()?;
        let trace = Arc::new(TraceStore::open(root.path())?);
        let store = SubmissionStore::open(root.path(), trace)?;
        let attempt = store.prepare(&request("work"), forge_providers::registry::default_id())?;
        assert!(matches!(
            attempt.retire_prepared()?,
            SubmissionRetirement::Cancelled
        ));
        assert!(attempt.begin_prompt().is_err());
        Ok(())
    }
}
