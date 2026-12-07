//! Apply durable native input receipts to host state only in the session owner.

use std::{collections::HashMap, sync::Arc};

use forge_provider_api::SubmissionId;
use futures_util::StreamExt;

use super::{
    command::{InputId, InputRevision},
    services::OwnerServices,
};
use crate::{
    input::{
        InputDelivery, InputDeliveryGuard, InputMessage, InputPurpose, InputRoute, InputUpdate,
    },
    provider::submission::{Submission, SubmissionRetirement, SubmissionState},
};

/// Describe an observed native execution result without transporting native diagnostic text.
#[derive(Clone)]
pub(crate) enum InputExecutionResult {
    /// Execution returned without an error; acceptance still requires receipt evidence.
    Completed,
    /// Execution was intentionally cancelled; delivery evidence still determines consumption.
    Cancelled,
    /// Execution failed; the receipt determines whether delivery is uncertain or accepted.
    Failed,
    /// Prompt admission refused the input before any provider work, for this reason. The
    /// prepared receipt was never sent, so the entry stays failed with the reason and its task
    /// keeps running.
    Refused(String),
}

/// Describe the observed dispatch lane after steering returns.
#[derive(Clone, Copy)]
pub(crate) enum InputDispatchActivity {
    /// Existing native or parent work can still own this steering input.
    Active,
    /// No active turn remains; a prepared receipt proves safe queue eligibility.
    Idle,
}

/// Explain why a prepared input no longer needs its selected dispatch.
#[derive(Clone, Copy)]
pub(crate) enum InputAbandonment {
    /// Intentional cancellation stopped this selected input before dispatch.
    Cancelled,
    /// The question/task revision no longer owns the input.
    Superseded,
    /// Explicit delivery control prevented dispatch.
    Paused,
    /// Host admission retracted the input before native dispatch, or the provider confirmed
    /// retraction of its output-free native history.
    Retracted,
    /// Configuration collection stopped admission before native dispatch.
    Reconfigured,
    /// The owner closed while this input still had preparation left.
    Shutdown,
}

/// Carry native facts to the owner without allowing the producer to select queue state.
pub(crate) enum InputReceiptFact {
    /// Report a failed preparation/dispatch worker at its original claimed revision.
    WorkerFailed { input: InputRevision },
    /// Bind a prepared receipt to the exact claimed input revision before dispatch.
    Prepared {
        input: InputRevision,
        submission: Arc<Submission>,
    },
    /// Read fresh durable evidence before making acceptance visible to input consumers.
    Acceptance { submission: SubmissionId },
    /// Settle delivery after native reconciliation and execution collection.
    Settled {
        submission: SubmissionId,
        result: InputExecutionResult,
        activity: InputDispatchActivity,
    },
    /// Collect a no-longer-needed prepared receipt without fabricating non-delivery.
    Abandoned {
        submission: SubmissionId,
        reason: InputAbandonment,
    },
}

impl InputReceiptFact {
    /// Get a stable log name without logging input content or provider tokens.
    #[cfg(test)]
    pub(super) fn name(&self) -> &'static str {
        match self {
            Self::WorkerFailed { .. } => "input_worker_failed",
            Self::Prepared { .. } => "input_receipt_prepared",
            Self::Acceptance { .. } => "input_receipt_acceptance",
            Self::Settled { .. } => "input_receipt_settled",
            Self::Abandoned { .. } => "input_receipt_abandoned",
        }
    }

    /// Get the host-created receipt identity shared by native and host observations.
    #[cfg(test)]
    pub(super) fn submission(&self) -> Option<&SubmissionId> {
        match self {
            Self::WorkerFailed { .. } => None,
            Self::Prepared { submission, .. } => Some(submission.receipt_id()),
            Self::Acceptance { submission }
            | Self::Settled { submission, .. }
            | Self::Abandoned { submission, .. } => Some(submission),
        }
    }

    /// Get the original claimed input when evidence precedes receipt binding.
    #[cfg(test)]
    pub(super) fn input(&self) -> Option<&InputRevision> {
        match self {
            Self::WorkerFailed { input } | Self::Prepared { input, .. } => Some(input),
            Self::Acceptance { .. } | Self::Settled { .. } | Self::Abandoned { .. } => None,
        }
    }
}

/// Retain receipt-to-input authority until host settlement commits successfully.
#[derive(Default)]
pub(super) struct InputReceipts {
    pending: HashMap<SubmissionId, TrackedInput>,
}

/// Identify independently observed receipt evidence without retaining a caller's wait.
pub(super) enum InputReceiptWake {
    /// The receipt watch changed; read its durable journal before applying it.
    Evidence(SubmissionId),
    /// The receipt watch ended without proving any new delivery state.
    Unavailable(SubmissionId),
}

impl InputReceipts {
    /// Revalidate the exact input and receipt before authorizing a new foreground invocation.
    pub(super) fn capture_dispatch(
        &self,
        input: &InputRevision,
        submission: &SubmissionId,
        services: &OwnerServices,
    ) -> Result<crate::input::InputMessage, InputReceiptError> {
        let tracked = self
            .pending
            .get(submission)
            .ok_or(InputReceiptError::Unknown)?;
        if tracked.input.id != input.id || tracked.input.revision != input.revision {
            return Err(InputReceiptError::StaleInput);
        }
        if !matches!(
            tracked
                .submission
                .record()
                .map_err(InputReceiptError::Receipt)?
                .delivery,
            SubmissionState::Prepared
        ) {
            return Err(InputReceiptError::DispatchUnavailable);
        }
        let message = if let Some(message) = &tracked.direct {
            message.clone()
        } else {
            services
                .input_store(input.id.as_str())
                .map_err(InputReceiptError::Queue)?
                .snapshot()
                .map_err(InputReceiptError::Queue)?
                .messages
                .into_iter()
                .find(|message| {
                    message.id == input.id.as_str()
                        && message.submission_id() == Some(submission.as_str())
                        && message.delivery() == InputDelivery::Delivering
                })
                .ok_or(InputReceiptError::StaleInput)?
        };
        if !super::question_input::delivery_is_current(services, &message, tracked.direct.is_some())
            .map_err(InputReceiptError::Queue)?
        {
            return Err(InputReceiptError::StaleInput);
        }
        Ok(message)
    }

    /// Restore only durable receipt evidence; reopening a session never dispatches input.
    pub(super) fn restore(
        &mut self,
        services: &OwnerServices,
    ) -> Result<Vec<InputUpdate>, InputReceiptError> {
        let mut updates = Vec::new();
        let mut snapshot = services
            .input
            .snapshot()
            .map_err(InputReceiptError::Queue)?;
        snapshot.messages.extend(
            services
                .check_inbox
                .snapshot()
                .map_err(InputReceiptError::Queue)?
                .messages,
        );
        for message in snapshot.messages {
            let Some(id) = &message.submission_id() else {
                continue;
            };
            let submission = services
                .submissions
                .submission(id)
                .map_err(InputReceiptError::Receipt)?;
            let record = submission.record().map_err(InputReceiptError::Receipt)?;
            if !matches!(
                record.delivery,
                SubmissionState::Accepted { .. } | SubmissionState::Sending { .. }
            ) {
                continue;
            }
            if record.request.harness_session_id != services.observer.session_id()
                || record.input_message_id.as_deref() != Some(message.id.as_str())
            {
                return Err(InputReceiptError::IdentityMismatch);
            }
            let id = submission.receipt_id().clone();
            let acceptance = submission.acceptance();
            let task_permit = record.task_receipt.clone();
            let route = message.route().ok_or(InputReceiptError::IdentityMismatch)?;
            self.pending.insert(
                id.clone(),
                TrackedInput {
                    input: InputRevision {
                        id: InputId::new(message.id)
                            .map_err(|_| InputReceiptError::IdentityMismatch)?,
                        revision: message.revision,
                    },
                    purpose: message.purpose,
                    direct: None,
                    task_permit,
                    route,
                    submission,
                    binding: ReceiptBinding::Bound,
                    acceptance,
                    observation: ReceiptObservation::Watching,
                    work: ReceiptWork::DeliveryUncertain,
                    accepted: false,
                },
            );
            if matches!(record.delivery, SubmissionState::Accepted { .. })
                && let Some(update) =
                    self.apply(InputReceiptFact::Acceptance { submission: id }, services)?
            {
                updates.push(update);
            }
        }
        Ok(updates)
    }

    /// Await independent receipt evidence even after the original input worker returns.
    pub(super) async fn next(&self) -> InputReceiptWake {
        let mut waiting = futures_util::stream::FuturesUnordered::new();
        for (id, tracked) in &self.pending {
            if !matches!(tracked.observation, ReceiptObservation::Watching) {
                continue;
            }
            let id = id.clone();
            // A cancelled select or a ready sibling must not consume the owner's watch version.
            let mut acceptance = tracked.acceptance.clone();
            let transcript = matches!(tracked.work, ReceiptWork::AwaitingTranscript)
                .then(|| tracked.submission.input_presentation());
            waiting.push(async move {
                let evidence = match transcript {
                    Some(mut transcript) => {
                        transcript.wait_for(|recorded| *recorded).await.map(drop)
                    }
                    None => acceptance.changed().await,
                };
                match evidence {
                    Ok(()) => InputReceiptWake::Evidence(id),
                    Err(_) => InputReceiptWake::Unavailable(id),
                }
            });
        }
        match waiting.next().await {
            Some(wake) => wake,
            None => std::future::pending().await,
        }
    }

    /// Retain failed evidence without repeatedly polling a closed or uncommittable observation.
    pub(super) fn suspend_observation(&mut self, id: &SubmissionId) {
        if let Some(tracked) = self.pending.get_mut(id) {
            tracked.observation = ReceiptObservation::Suspended;
        }
    }

    /// Apply one correlated receipt fact and retain authority if its commit fails.
    pub(super) fn apply(
        &mut self,
        fact: InputReceiptFact,
        services: &OwnerServices,
    ) -> Result<Option<InputUpdate>, InputReceiptError> {
        let receipt = match &fact {
            InputReceiptFact::Acceptance { submission }
            | InputReceiptFact::Settled { submission, .. }
            | InputReceiptFact::Abandoned { submission, .. } => Some(submission),
            _ => None,
        };
        if let Some(receipt) = receipt
            && self
                .pending
                .get(receipt)
                .is_some_and(|tracked| tracked.direct.is_some())
        {
            self.apply_direct_fact(receipt, &fact, services)?;
            return Ok(None);
        }
        match fact {
            InputReceiptFact::WorkerFailed { input } => {
                let registered = self
                    .pending
                    .iter()
                    .find(|(_, tracked)| {
                        tracked.input.id == input.id && tracked.input.revision == input.revision
                    })
                    .map(|(id, _)| id.clone());
                if let Some(submission) = registered {
                    return self.apply(
                        InputReceiptFact::Settled {
                            submission,
                            result: InputExecutionResult::Failed,
                            activity: InputDispatchActivity::Active,
                        },
                        services,
                    );
                }
                services
                    .input_store(input.id.as_str())
                    .map_err(InputReceiptError::Queue)?
                    .delivery_if_current(
                        input.id.as_str(),
                        InputDeliveryGuard::Claimed(input.revision),
                        Some(InputDelivery::Failed),
                        None,
                        Some("Input preparation failed before provider dispatch".into()),
                    )
                    .map_err(InputReceiptError::Queue)
            }
            InputReceiptFact::Prepared { input, submission } => {
                self.register(input, submission, None, services)
            }
            InputReceiptFact::Acceptance { submission } => {
                self.observe_one(&submission, services)?;
                let tracked = self
                    .pending
                    .get_mut(&submission)
                    .ok_or(InputReceiptError::Unknown)?;
                if !tracked.accepted {
                    return Err(InputReceiptError::AcceptanceUnconfirmed);
                }
                let settled = !matches!(tracked.work, ReceiptWork::Running);
                let remove = settled && !tracked.awaiting_transcript()?;
                if settled && !remove {
                    tracked.work = ReceiptWork::AwaitingTranscript;
                }
                let delivery = if remove {
                    None
                } else {
                    Some(InputDelivery::Accepted)
                };
                let update = tracked.commit_delivery(services, delivery, None);
                if remove
                    && (update.is_ok() || matches!(&update, Err(InputReceiptError::StaleInput)))
                {
                    self.pending.remove(&submission);
                }
                let update = match update {
                    Ok(update) => {
                        if let Some(tracked) = self.pending.get_mut(&submission) {
                            tracked.acceptance.borrow_and_update();
                            tracked.observation = ReceiptObservation::Watching;
                        }
                        Some(update)
                    }
                    Err(InputReceiptError::StaleInput) => {
                        self.pending.remove(&submission);
                        None
                    }
                    Err(error) => return Err(error),
                };
                Ok(update)
            }
            InputReceiptFact::Settled {
                submission,
                result,
                activity,
            } => {
                self.observe_one(&submission, services)?;
                let tracked = self
                    .pending
                    .get_mut(&submission)
                    .ok_or(InputReceiptError::Unknown)?;
                if tracked.retired_by_stop(services)? {
                    self.pending.remove(&submission);
                    return Ok(None);
                }
                let retirement = tracked
                    .submission
                    .retire_prepared()
                    .map_err(|error| InputReceiptError::Receipt(error.into()))?;
                if retirement == SubmissionRetirement::Accepted {
                    tracked.observe_acceptance(services)?;
                    if tracked.awaiting_transcript()? {
                        let update = tracked.commit_delivery(
                            services,
                            Some(InputDelivery::Accepted),
                            None,
                        )?;
                        tracked.work = ReceiptWork::AwaitingTranscript;
                        return Ok(Some(update));
                    }
                }
                let delivery = match retirement {
                    SubmissionRetirement::Accepted => None,
                    SubmissionRetirement::Cancelled
                        if matches!(result, InputExecutionResult::Cancelled) =>
                    {
                        None
                    }
                    SubmissionRetirement::Cancelled
                        if tracked.route == InputRoute::Steering
                            && matches!(activity, InputDispatchActivity::Idle) =>
                    {
                        Some(InputDelivery::Queued)
                    }
                    SubmissionRetirement::Cancelled => Some(InputDelivery::Failed),
                    SubmissionRetirement::Sending => Some(InputDelivery::Unknown),
                };
                if delivery == Some(InputDelivery::Failed)
                    && !matches!(result, InputExecutionResult::Refused(_))
                {
                    tracked.pause_task(services)?;
                }
                let error = match (&delivery, &result) {
                    (Some(InputDelivery::Queued), _)
                    | (None, InputExecutionResult::Completed | InputExecutionResult::Cancelled) => {
                        None
                    }
                    (Some(InputDelivery::Unknown), _) => {
                        Some("Delivery unconfirmed. Reconcile before retrying.".into())
                    }
                    (Some(InputDelivery::Failed), InputExecutionResult::Refused(reason)) => {
                        Some(reason.clone())
                    }
                    (Some(InputDelivery::Failed), _) => {
                        Some("Provider did not confirm message acceptance".into())
                    }
                    (None, InputExecutionResult::Failed | InputExecutionResult::Refused(_)) => {
                        Some("Input execution failed after message acceptance".into())
                    }
                    (Some(InputDelivery::Delivering | InputDelivery::Accepted), _) => {
                        unreachable!("settlement selects only terminal or safely queued delivery")
                    }
                };
                // A cancelled turn whose input never reached the provider retracts that input.
                let update = if matches!(result, InputExecutionResult::Cancelled)
                    && retirement == SubmissionRetirement::Cancelled
                {
                    match tracked.commit_retraction(services) {
                        Ok(update) => update,
                        Err(InputReceiptError::StaleInput) => {
                            // Stop can restore the unsent prompt before its worker exits.
                            self.pending.remove(&submission);
                            return Ok(None);
                        }
                        Err(error) => return Err(error),
                    }
                } else {
                    tracked.commit_delivery(services, delivery, error)?
                };
                if retirement == SubmissionRetirement::Sending {
                    tracked.work = ReceiptWork::DeliveryUncertain;
                } else {
                    self.pending.remove(&submission);
                }
                Ok(Some(update))
            }
            InputReceiptFact::Abandoned { submission, reason } => {
                self.observe_one(&submission, services)?;
                let tracked = self
                    .pending
                    .get_mut(&submission)
                    .ok_or(InputReceiptError::Unknown)?;
                if tracked.retired_by_stop(services)? {
                    self.pending.remove(&submission);
                    return Ok(None);
                }
                let retirement = match reason {
                    InputAbandonment::Paused
                    | InputAbandonment::Reconfigured
                    | InputAbandonment::Shutdown => tracked.submission.retire_prepared_for_queue(),
                    InputAbandonment::Cancelled
                    | InputAbandonment::Superseded
                    | InputAbandonment::Retracted => tracked.submission.retire_prepared(),
                }
                .map_err(|error| InputReceiptError::Receipt(error.into()))?;
                if retirement == SubmissionRetirement::Accepted {
                    tracked.observe_acceptance(services)?;
                }
                let delivery = match retirement {
                    SubmissionRetirement::Accepted => None,
                    SubmissionRetirement::Sending => Some(InputDelivery::Unknown),
                    SubmissionRetirement::Cancelled => match reason {
                        InputAbandonment::Cancelled
                        | InputAbandonment::Superseded
                        | InputAbandonment::Retracted => None,
                        InputAbandonment::Paused
                        | InputAbandonment::Reconfigured
                        | InputAbandonment::Shutdown => Some(InputDelivery::Queued),
                    },
                };
                // Confirmed native history retraction removes an accepted prompt as completely as
                // journal retirement removes an unsent one, so both return the prompt to the user.
                let retracted = match reason {
                    InputAbandonment::Cancelled => retirement == SubmissionRetirement::Cancelled,
                    InputAbandonment::Retracted => matches!(
                        retirement,
                        SubmissionRetirement::Cancelled | SubmissionRetirement::Accepted
                    ),
                    InputAbandonment::Paused
                    | InputAbandonment::Reconfigured
                    | InputAbandonment::Shutdown
                    | InputAbandonment::Superseded => false,
                };
                if retirement == SubmissionRetirement::Accepted
                    && !retracted
                    && tracked.awaiting_transcript()?
                {
                    let update =
                        tracked.commit_delivery(services, Some(InputDelivery::Accepted), None)?;
                    tracked.work = ReceiptWork::AwaitingTranscript;
                    return Ok(Some(update));
                }
                let update = if retracted {
                    tracked.commit_retraction(services)?
                } else {
                    tracked.commit_delivery(
                        services,
                        delivery,
                        (retirement == SubmissionRetirement::Sending)
                            .then(|| "Delivery unconfirmed. Reconcile before retrying.".into()),
                    )?
                };
                if retirement == SubmissionRetirement::Sending {
                    tracked.work = ReceiptWork::DeliveryUncertain;
                } else {
                    self.pending.remove(&submission);
                }
                Ok(Some(update))
            }
        }
    }

    /// Finish direct task delivery against its original task revision and provider receipt.
    fn apply_direct_fact(
        &mut self,
        receipt: &SubmissionId,
        fact: &InputReceiptFact,
        services: &OwnerServices,
    ) -> Result<(), InputReceiptError> {
        let tracked = self
            .pending
            .get_mut(receipt)
            .ok_or(InputReceiptError::Unknown)?;
        tracked.observe_acceptance(services)?;
        if matches!(fact, InputReceiptFact::Acceptance { .. }) {
            if !tracked.accepted {
                return Err(InputReceiptError::AcceptanceUnconfirmed);
            }
            tracked.acceptance.borrow_and_update();
            return Ok(());
        }
        let retirement = match fact {
            InputReceiptFact::Abandoned {
                reason: InputAbandonment::Cancelled,
                ..
            } if matches!(
                tracked.purpose,
                InputPurpose::Question { .. } | InputPurpose::Clarification { .. }
            ) =>
            {
                tracked.submission.retire_prepared_for_queue()
            }
            InputReceiptFact::Abandoned {
                reason:
                    InputAbandonment::Reconfigured
                    | InputAbandonment::Shutdown
                    | InputAbandonment::Paused,
                ..
            } => tracked.submission.retire_prepared_for_queue(),
            _ => tracked.submission.retire_prepared(),
        }
        .map_err(|error| InputReceiptError::Receipt(error.into()))?;
        tracked.observe_acceptance(services)?;
        if retirement == SubmissionRetirement::Sending
            || retirement == SubmissionRetirement::Cancelled
                && matches!(
                    fact,
                    InputReceiptFact::Settled {
                        result: InputExecutionResult::Failed | InputExecutionResult::Refused(_),
                        ..
                    }
                )
        {
            fail_direct_source(services, &tracked.purpose, tracked.input.id.as_str())?;
        }
        self.pending.remove(receipt);
        Ok(())
    }

    /// Apply receipt evidence before terminal foreground reducers can inspect task progress.
    pub(super) fn observe_acceptance(
        &mut self,
        services: &OwnerServices,
    ) -> Result<(), InputReceiptError> {
        for tracked in self.pending.values_mut() {
            tracked.observe_acceptance(services)?;
        }
        Ok(())
    }

    /// Bind a direct dispatch to the input already selected from its owner.
    pub(super) fn register_direct(
        &mut self,
        input: InputRevision,
        submission: Arc<Submission>,
        message: InputMessage,
        route: InputRoute,
        services: &OwnerServices,
    ) -> Result<Option<InputUpdate>, InputReceiptError> {
        self.register(input, submission, Some((message, route)), services)
    }

    /// Register only a receipt for this session and the exact claimed input content.
    fn register(
        &mut self,
        input: InputRevision,
        submission: Arc<Submission>,
        direct: Option<(InputMessage, InputRoute)>,
        services: &OwnerServices,
    ) -> Result<Option<InputUpdate>, InputReceiptError> {
        let record = submission.record().map_err(InputReceiptError::Receipt)?;
        if record.request.harness_session_id != services.observer.session_id()
            || record.input_message_id.as_deref() != Some(input.id.as_str())
        {
            return Err(InputReceiptError::IdentityMismatch);
        }
        self.release_reconciled(services)?;
        if self.pending.contains_key(submission.receipt_id()) {
            return Err(InputReceiptError::AlreadyRegistered);
        }
        let message = if let Some((message, _)) = &direct {
            if message.id != input.id.as_str() || message.revision != input.revision {
                return Err(InputReceiptError::StaleInput);
            }
            message.clone()
        } else {
            services
                .input_store(input.id.as_str())
                .map_err(InputReceiptError::Queue)?
                .snapshot()
                .map_err(InputReceiptError::Queue)?
                .messages
                .into_iter()
                .find(|message| {
                    message.id == input.id.as_str()
                        && message.revision == input.revision
                        && message.delivery() == InputDelivery::Delivering
                })
                .ok_or(InputReceiptError::StaleInput)?
        };
        let route = direct
            .as_ref()
            .map(|(_, route)| *route)
            .or_else(|| message.route())
            .ok_or(InputReceiptError::StaleInput)?;
        let id = submission.receipt_id().clone();
        let acceptance = submission.acceptance();
        let task_permit = match record.task_receipt.clone() {
            Some(permit) => Some(permit),
            None => captured_task_receipt_authority(&message.purpose, services)?,
        };
        if direct.is_some()
            && task_permit.is_none()
            && matches!(
                message.purpose,
                InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
            )
        {
            return Err(InputReceiptError::StaleInput);
        }
        if let Some(permit) = &task_permit {
            submission
                .bind_task_receipt(permit.clone())
                .map_err(InputReceiptError::Receipt)?;
        }
        self.pending.insert(
            id.clone(),
            TrackedInput {
                input,
                purpose: message.purpose,
                direct: direct.map(|(message, _)| message),
                task_permit,
                route,
                submission,
                binding: ReceiptBinding::Claimed,
                acceptance,
                observation: ReceiptObservation::Watching,
                work: ReceiptWork::Running,
                accepted: false,
            },
        );
        // Keep the receipt even when task activation or queue binding cannot commit.
        let tracked = self
            .pending
            .get_mut(&id)
            .expect("inserted receipt is retained by its owner");
        tracked.observe_acceptance(services)?;
        if tracked.direct.is_some() {
            return Ok(None);
        }
        tracked
            .commit_delivery(services, Some(InputDelivery::Delivering), None)
            .map(Some)
    }

    /// Retire uncertain-worker watches only after receipt proof and an explicit queue transition.
    fn release_reconciled(&mut self, services: &OwnerServices) -> Result<(), InputReceiptError> {
        let mut snapshot = services
            .input
            .snapshot()
            .map_err(InputReceiptError::Queue)?;
        snapshot.messages.extend(
            services
                .check_inbox
                .snapshot()
                .map_err(InputReceiptError::Queue)?
                .messages,
        );
        let mut retired = Vec::new();
        for (id, tracked) in &mut self.pending {
            if !matches!(tracked.work, ReceiptWork::DeliveryUncertain) {
                continue;
            }
            let record = tracked
                .submission
                .record()
                .map_err(InputReceiptError::Receipt)?;
            if matches!(record.delivery, SubmissionState::Sending { .. }) {
                continue;
            }
            let still_bound = snapshot.messages.iter().any(|message| {
                message.id == tracked.input.id.as_str()
                    && message.submission_id() == Some(id.as_str())
            });
            if !still_bound {
                tracked.observe_acceptance(services)?;
                retired.push(id.clone());
            }
        }
        for id in retired {
            self.pending.remove(&id);
        }
        Ok(())
    }

    /// Report whether acceptance of this receipt also acknowledges task entry or continuation
    /// input, which changes task state that clients read from the session snapshot.
    pub(super) fn carries_task_input(&self, id: &SubmissionId) -> bool {
        self.pending.get(id).is_some_and(|tracked| {
            matches!(
                tracked.purpose,
                InputPurpose::TaskEntry { .. } | InputPurpose::TaskContinuation { .. }
            )
        })
    }

    /// Revalidate durable acceptance independently of notification ordering.
    fn observe_one(
        &mut self,
        id: &SubmissionId,
        services: &OwnerServices,
    ) -> Result<(), InputReceiptError> {
        self.pending
            .get_mut(id)
            .ok_or(InputReceiptError::Unknown)?
            .observe_acceptance(services)
    }
}

/// Capture the task's observation fence before native callbacks can advance its control revision.
fn captured_task_receipt_authority(
    purpose: &InputPurpose,
    services: &OwnerServices,
) -> Result<Option<crate::task::TaskReceiptPermit>, InputReceiptError> {
    let revision = match purpose {
        InputPurpose::TaskEntry { revision, .. }
        | InputPurpose::TaskContinuation { revision, .. } => revision,
        _ => return Ok(None),
    };
    Ok(services
        .tasks
        .current()
        .map_err(InputReceiptError::Task)?
        .filter(|task| &task.revision == revision)
        .map(|task| task.permit().receipt()))
}

/// Retain the exact task purpose selected before native dispatch.
struct TrackedInput {
    input: InputRevision,
    purpose: InputPurpose,
    direct: Option<InputMessage>,
    task_permit: Option<crate::task::TaskReceiptPermit>,
    route: InputRoute,
    submission: Arc<Submission>,
    binding: ReceiptBinding,
    acceptance: tokio::sync::watch::Receiver<bool>,
    observation: ReceiptObservation,
    work: ReceiptWork,
    accepted: bool,
}

/// Keep uncertain delivery observed after its dispatch worker has finished.
enum ReceiptWork {
    Running,
    DeliveryUncertain,
    AwaitingTranscript,
}

/// Keep failed observation owned without a permanently-ready retry loop.
enum ReceiptObservation {
    Watching,
    Suspended,
}

/// Distinguish authority before and after the queue binds its native receipt.
enum ReceiptBinding {
    Claimed,
    Bound,
}

impl TrackedInput {
    /// A transport worker can finish after Stop has retired its queue authority.
    fn retired_by_stop(&self, services: &OwnerServices) -> Result<bool, InputReceiptError> {
        match self.purpose {
            // A Stop removes a task input it retired, so no queue entry is left to settle.
            InputPurpose::User
            | InputPurpose::TaskEntry { .. }
            | InputPurpose::TaskContinuation { .. } => Ok(self
                .submission
                .record()
                .map_err(InputReceiptError::Receipt)?
                .retired_for_stop()),
            InputPurpose::CheckResult { .. } => {
                let snapshot = services
                    .check_inbox
                    .snapshot()
                    .map_err(InputReceiptError::Queue)?;
                Ok(snapshot
                    .messages
                    .iter()
                    .all(|message| message.id != self.input.id.as_str()))
            }
            _ => Ok(false),
        }
    }

    /// Keep the queue copy until the exchange owns the accepted user's text.
    fn awaiting_transcript(&self) -> Result<bool, InputReceiptError> {
        if self.route != InputRoute::Steering || !matches!(self.purpose, InputPurpose::User) {
            return Ok(false);
        }
        let record = self
            .submission
            .record()
            .map_err(InputReceiptError::Receipt)?;
        Ok(record.steering_target().is_some() && !*self.submission.input_presentation().borrow())
    }

    /// Atomically reject a stale worker before it can overwrite a newer input attempt.
    fn commit_delivery(
        &mut self,
        services: &OwnerServices,
        delivery: Option<InputDelivery>,
        error: Option<String>,
    ) -> Result<InputUpdate, InputReceiptError> {
        let update = services
            .input_store(self.input.id.as_str())
            .map_err(InputReceiptError::Queue)?
            .delivery_if_current(
                self.input.id.as_str(),
                self.guard(),
                delivery,
                Some(self.submission.id().into()),
                error,
            )
            .map_err(InputReceiptError::Queue)?
            .ok_or(InputReceiptError::StaleInput)?;
        self.binding = ReceiptBinding::Bound;
        Ok(update)
    }

    /// Retire the retracted input and keep a user prompt as an unsent queue entry.
    fn commit_retraction(
        &mut self,
        services: &OwnerServices,
    ) -> Result<InputUpdate, InputReceiptError> {
        let update = services
            .input_store(self.input.id.as_str())
            .map_err(InputReceiptError::Queue)?
            .retract(self.input.id.as_str(), self.guard())
            .map_err(InputReceiptError::Queue)?
            .ok_or(InputReceiptError::StaleInput)?;
        self.binding = ReceiptBinding::Bound;
        Ok(update)
    }

    /// Get the queue authority this receipt holds before and after its binding commits.
    fn guard(&self) -> InputDeliveryGuard<'_> {
        match self.binding {
            ReceiptBinding::Claimed => InputDeliveryGuard::Claimed(self.input.revision),
            ReceiptBinding::Bound => InputDeliveryGuard::Receipt(self.submission.receipt_id()),
        }
    }

    /// Commit task activation before exposing native acceptance to host reducers.
    fn observe_acceptance(&mut self, services: &OwnerServices) -> Result<(), InputReceiptError> {
        if self.accepted
            || !matches!(
                self.submission
                    .record()
                    .map_err(InputReceiptError::Receipt)?
                    .delivery,
                SubmissionState::Accepted { .. }
            )
        {
            return Ok(());
        }
        if self.direct.is_some() {
            match &self.purpose {
                InputPurpose::Question { .. } => services
                    .questions
                    .admitted(self.input.id.as_str())
                    .map_err(InputReceiptError::Queue)?,
                InputPurpose::Clarification { .. } => services
                    .questions
                    .retire_targeted_clarification(self.input.id.as_str())
                    .map_err(InputReceiptError::Queue)?,
                InputPurpose::QuestionContinuation { exchange_id } => services
                    .questions
                    .chat_continuation_admitted(exchange_id)
                    .map_err(InputReceiptError::Queue)?,
                InputPurpose::ExplicitQuestionContinuation { .. } => services
                    .questions
                    .retire_explicit_continuation(self.input.id.as_str())
                    .map_err(InputReceiptError::Queue)?,
                _ => {}
            }
        }
        if let InputPurpose::CheckResult {
            exchange_id,
            run_id,
        } = &self.purpose
        {
            tracing::info!(target: "forge::harness", event_name = "check_result.accepted",
                session_id = services.observer.session_id(), exchange_id, run_id,
                input_id = self.input.id.as_str(), submission_id = self.submission.receipt_id().as_str(),
                "Provider accepted check result");
        }
        let acknowledgement = match &self.purpose {
            InputPurpose::TaskEntry { revision, id, .. } => {
                Some((crate::task::TaskReceiptInput::Entry, revision, id))
            }
            InputPurpose::TaskContinuation { revision, id, .. } => {
                Some((crate::task::TaskReceiptInput::Continuation, revision, id))
            }
            InputPurpose::Clarification { .. }
            | InputPurpose::User
            | InputPurpose::CheckResult { .. }
            | InputPurpose::Question { .. }
            | InputPurpose::QuestionContinuation { .. }
            | InputPurpose::ExplicitQuestionContinuation { .. } => None,
        };
        if let Some((kind, revision, id)) = acknowledgement {
            let now = now_ms()?;
            // The acknowledgement commits through the history writer, after every write queued
            // before it.
            services
                .history
                .exclusive(|store| match (&self.task_permit, kind) {
                    (Some(permit), kind) => services
                        .tasks
                        .acknowledge_dispatched_input(store, permit, id, kind, now),
                    (None, crate::task::TaskReceiptInput::Entry) => {
                        services.tasks.acknowledge_entry(store, revision, id, now)
                    }
                    (None, crate::task::TaskReceiptInput::Continuation) => services
                        .tasks
                        .acknowledge_continuation(store, revision, id, now),
                })
                .and_then(|acknowledged| acknowledged)
                .map_err(InputReceiptError::Task)?;
        }
        self.accepted = true;
        Ok(())
    }

    /// Pause only the still-current task whose input could not be delivered.
    fn pause_task(&self, services: &OwnerServices) -> Result<(), InputReceiptError> {
        Self::pause_task_input(services, &self.purpose)
    }

    fn pause_task_input(
        services: &OwnerServices,
        purpose: &InputPurpose,
    ) -> Result<(), InputReceiptError> {
        let revision = match purpose {
            InputPurpose::TaskEntry { revision, .. }
            | InputPurpose::TaskContinuation { revision, .. } => revision,
            InputPurpose::Clarification { .. }
            | InputPurpose::User
            | InputPurpose::CheckResult { .. }
            | InputPurpose::Question { .. }
            | InputPurpose::QuestionContinuation { .. }
            | InputPurpose::ExplicitQuestionContinuation { .. } => return Ok(()),
        };
        let mut store = crate::storage::writer::HistoryWriter::lease_for(&services.root)
            .map_err(InputReceiptError::Task)?;
        match services.tasks.change(
            &mut store,
            Some(revision),
            crate::task::TaskChange::Pause,
            now_ms()?,
        ) {
            Ok(_) => Ok(()),
            Err(error) if error.is::<crate::task::StaleTask>() => Ok(()),
            Err(error) => Err(InputReceiptError::Task(error)),
        }
    }
}

/// Prevent an automatic retry after a failed delivery, even before receipt creation.
pub(super) fn fail_direct_source(
    services: &OwnerServices,
    purpose: &InputPurpose,
    id: &str,
) -> Result<(), InputReceiptError> {
    match purpose {
        InputPurpose::QuestionContinuation { exchange_id } => services
            .questions
            .chat_continuation_admitted(exchange_id)
            .map_err(InputReceiptError::Queue),
        InputPurpose::ExplicitQuestionContinuation { .. } => services
            .questions
            .retire_explicit_continuation(id)
            .map_err(InputReceiptError::Queue),
        InputPurpose::Clarification { .. } => services
            .questions
            .retire_targeted_clarification(id)
            .map_err(InputReceiptError::Queue),
        _ => TrackedInput::pause_task_input(services, purpose),
    }
}

/// Distinguish invalid receipt authority, unavailable observation, and failed durable host commits.
#[derive(Debug, thiserror::Error)]
pub(crate) enum InputReceiptError {
    /// Receipt evidence already forbids starting another invocation for this input.
    #[error("input receipt does not authorize a new foreground dispatch")]
    DispatchUnavailable,
    /// Intake ended before this fact was admitted.
    #[error("exchange owner closed before input receipt intake")]
    #[cfg(test)]
    OwnerClosed,
    /// The owner retains admitted work even when its acknowledgment cannot be observed.
    #[error("input receipt application was not observed")]
    #[cfg(test)]
    ObservationLost,
    /// This owner has no registered dispatch for the given receipt.
    #[error("input receipt is not registered with this exchange owner")]
    Unknown,
    /// A producer tried to replace an already-bound receipt.
    #[error("input receipt is already registered")]
    AlreadyRegistered,
    /// Native receipt authority does not match this session and input.
    #[error("input receipt identity does not match the selected session input")]
    IdentityMismatch,
    /// Input changed before preparation could bind its receipt.
    #[error("input changed before receipt registration")]
    StaleInput,
    /// Notification alone does not certify acceptance.
    #[error("input acceptance is not confirmed by its durable receipt")]
    AcceptanceUnconfirmed,
    /// The existing receipt journal could not supply durable evidence.
    #[error("input receipt evidence is unavailable")]
    Receipt(#[source] anyhow::Error),
    /// A queue commit failed; the owner retains the registered receipt for reconciliation.
    #[error("input delivery state could not be committed")]
    Queue(#[source] anyhow::Error),
    /// A revision-scoped task acknowledgment or failure settlement did not commit.
    #[error("input task state could not be committed")]
    Task(#[source] anyhow::Error),
    /// The host clock cannot produce the persisted event timestamp.
    #[error("input receipt timestamp is unavailable")]
    Clock,
}

impl InputReceiptError {
    /// Fence further execution when durable receipt or host state cannot be established.
    pub(super) fn fences_execution(&self) -> bool {
        match self {
            Self::Receipt(_) | Self::Queue(_) | Self::Task(_) | Self::Clock => true,
            #[cfg(test)]
            Self::OwnerClosed | Self::ObservationLost => false,
            Self::Unknown
            | Self::AlreadyRegistered
            | Self::IdentityMismatch
            | Self::StaleInput
            | Self::AcceptanceUnconfirmed => false,
            Self::DispatchUnavailable => false,
        }
    }
}

/// Create the checked host timestamp used by existing task journal reducers.
fn now_ms() -> Result<i64, InputReceiptError> {
    let elapsed = std::time::SystemTime::now()
        .duration_since(std::time::UNIX_EPOCH)
        .map_err(|_| InputReceiptError::Clock)?;
    i64::try_from(elapsed.as_millis()).map_err(|_| InputReceiptError::Clock)
}
