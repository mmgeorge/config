//! Admit question replies and chat continuations at the exchange owner's update boundary.

use forge_protocol::{message::SessionEvent, outbound::MessageSender};
use tokio::time::Instant;

use super::services::OwnerServices;
use crate::{
    input::{InputIntent, InputMessage, InputPurpose},
    storage::pending_messages::{PendingPayload, PendingSource, QuestionSource},
};

/// Report which question revision the owner reconciled.
pub(crate) struct QuestionInputProgress {
    /// Current committed question-list revision after this update step.
    pub(crate) revision: u64,
}

/// Retain automatic question scheduling and notification deduplication on the exchange owner.
pub(super) struct QuestionInputs {
    requested: bool,
    retry_at: Option<Instant>,
    published_revision: Option<u64>,
}

impl Default for QuestionInputs {
    /// Request initial recovery of unacknowledged question outbox records without requiring a UI.
    fn default() -> Self {
        Self {
            requested: true,
            retry_at: None,
            published_revision: None,
        }
    }
}

impl QuestionInputs {
    /// Request reconciliation after committed question changes or an explicit internal readiness event.
    pub(super) fn request(&mut self) {
        self.requested = true;
    }

    /// Reconcile durable receipts and keep the retry deadline off the native delivery path.
    pub(super) fn update(
        &mut self,
        services: &OwnerServices,
        messages: Option<&MessageSender>,
    ) -> Result<Option<QuestionInputProgress>, QuestionInputError> {
        if !self.requested
            || self
                .retry_at
                .is_some_and(|deadline| Instant::now() < deadline)
        {
            return Ok(None);
        }
        let result = self.reconcile(services, messages);
        match &result {
            Ok(_) => {
                self.requested = false;
                self.retry_at = None;
            }
            Err(_) => {
                self.retry_at = Some(Instant::now() + std::time::Duration::from_millis(250));
            }
        }
        result.map(Some)
    }

    /// Observe changes and bounded retry readiness without retaining any domain lock while waiting.
    ///
    /// A committed question change requests reconciliation in the same poll that observes it.
    /// An abandoned `question_ask` can move an answer to the outbox outside owner intake.
    pub(super) async fn next(&mut self, changes: &mut tokio::sync::watch::Receiver<u64>) {
        if self.requested {
            match self.retry_at {
                Some(deadline) => tokio::time::sleep_until(deadline).await,
                None => tokio::task::yield_now().await,
            }
            return;
        }
        match changes.changed().await {
            Ok(()) => self.requested = true,
            // A closed question controller produces no further changes to reconcile.
            Err(_) => std::future::pending().await,
        }
    }

    /// Reconcile the outbox with the provider receipts and publish the current question revision.
    fn reconcile(
        &mut self,
        services: &OwnerServices,
        messages: Option<&MessageSender>,
    ) -> Result<QuestionInputProgress, QuestionInputError> {
        if let Some(input) = services
            .questions
            .explicit_continuation()
            .map_err(QuestionInputError::QuestionState)?
        {
            let settled = directed_delivery_settled(services, input.id.as_str())
                .map_err(QuestionInputError::InputState)?;
            if settled
                || !services
                    .questions
                    .workflow_continuation_is_current(&input.exchange)
                    .map_err(QuestionInputError::QuestionState)?
            {
                services
                    .questions
                    .retire_explicit_continuation(input.id.as_str())
                    .map_err(QuestionInputError::QuestionState)?;
            }
        }

        let snapshot = services
            .questions
            .snapshot()
            .map_err(QuestionInputError::QuestionState)?;
        let revision = snapshot.revision;
        if self.published_revision != Some(revision) {
            services.input.changed.notify_one();
            services.publications.publish_once(
                super::publication::PublicationOrigin::Questions(revision),
                SessionEvent {
                    session_id: services.observer.session_id().into(),
                    event: "questions_changed".into(),
                    payload: serde_json::to_value(snapshot)?,
                },
                messages,
            )?;
            self.published_revision = Some(revision);
        }
        Ok(QuestionInputProgress { revision })
    }
}

fn directed_delivery_settled(services: &OwnerServices, id: &str) -> anyhow::Result<bool> {
    use crate::provider::submission::SendAttemptState;
    Ok(services
        .submissions
        .latest_input_record(services.observer.session_id(), id)?
        .is_some_and(|record| match record.delivery {
            SendAttemptState::Accepted { .. } | SendAttemptState::Discarded => true,
            SendAttemptState::Cancelled => !record.returns_to_queue(),
            SendAttemptState::Prepared | SendAttemptState::Sending { .. } => false,
        }))
}

/// Select a committed reply under its original operation identity.
pub(super) fn pending_reply(
    services: &OwnerServices,
    active: Option<&crate::provider::InvocationScope>,
    in_flight: impl Fn(&str) -> bool,
) -> anyhow::Result<Option<InputMessage>> {
    use forge_provider_api::forge::TurnKind;

    for message in services.pending.snapshot() {
        if in_flight(&message.id)
            || services.pending.awaits_tool_confirmation(&message.id)
            || !pending_delivery_ready(services, &message.id, active)?
        {
            continue;
        }
        let payload = message.decode()?;
        if matches!(&payload, PendingPayload::ManagedMessage(_)) {
            continue;
        }
        let (input, source) = payload.into_input_and_source()?;
        let PendingSource::Question(QuestionSource {
            exchange_ids,
            task_id,
            message_kind,
            text,
        }) = source
        else {
            continue;
        };
        if services.questions.pending_reply_waits_for_turn(
            &exchange_ids,
            active.map(|scope| scope.exchange_id.as_str()),
        ) {
            continue;
        }
        if let Some(owner) = &task_id
            && services
                .tasks
                .current()?
                .as_ref()
                .is_none_or(|task| task.id.as_str() != owner)
        {
            continue;
        }
        let (reply, additional_replies) = match input.turn().kind() {
            TurnKind::QuestionResponse { response } => (response, &[][..]),
            TurnKind::QuestionBatch { responses } => responses
                .split_first()
                .ok_or_else(|| anyhow::anyhow!("pending question reply batch is empty"))?,
            _ => anyhow::bail!("pending question reply has a different provider input kind"),
        };
        let question_id = reply.question_id.clone().try_into()?;
        if services.questions.has_live_wait(&question_id) {
            continue;
        }
        if additional_replies.iter().any(|reply| {
            crate::question::QuestionId::try_from(reply.question_id.clone())
                .is_ok_and(|id| services.questions.has_live_wait(&id))
        }) {
            continue;
        }
        let offer = InputMessage::queued(crate::input::InputDraft {
            id: message.id.clone(),
            text,
            purpose: InputPurpose::Question {
                content_revision: Some(reply.revision),
                question_id,
                task_id,
                message_kind,
                reply: reply.clone(),
                additional_replies: additional_replies.to_vec(),
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        });
        return Ok(Some(offer.with_turn(input.turn().clone())));
    }
    Ok(None)
}

/// Recheck ownership at dispatch, including replies retained across an exchange interrupt.
pub(super) fn delivery_is_current(
    services: &OwnerServices,
    message: &InputMessage,
    direct: bool,
) -> anyhow::Result<bool> {
    if direct && services.pending.contains(&message.id) {
        return Ok(true);
    }
    if direct && matches!(message.purpose, InputPurpose::Question { .. }) {
        return Ok(services
            .questions
            .outbox()?
            .iter()
            .any(|reply| reply.id == message.id));
    }
    if direct
        && matches!(
            message.purpose,
            InputPurpose::ExplicitQuestionContinuation { .. }
        )
        && !services
            .questions
            .explicit_continuation()?
            .is_some_and(|input| input.id.as_str() == message.id)
    {
        return Ok(false);
    }
    Ok(crate::input::input_purpose_is_current(
        &services.tasks,
        &services.questions,
        &message.purpose,
        &services.root,
        services.observer.session_id(),
    )?)
}

/// A plan or exchange clarification uses its existing discussion model and exact target.
pub(super) fn pending_clarification(
    services: &OwnerServices,
) -> anyhow::Result<Option<InputMessage>> {
    for pending in services.pending.snapshot() {
        let payload = pending.decode()?;
        if matches!(&payload, PendingPayload::ManagedMessage(_)) {
            continue;
        }
        let (input, source) = payload.into_input_and_source()?;
        let PendingSource::Clarification { target, text, .. } = source else {
            continue;
        };
        let message = InputMessage::queued(crate::input::InputDraft {
            id: pending.id.clone(),
            text,
            purpose: InputPurpose::Clarification { target },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        })
        .with_turn(input.turn().clone());
        if pending_delivery_ready(services, &message.id, None)?
            && delivery_is_current(services, &message, false)?
        {
            return Ok(Some(message));
        }
    }
    Ok(None)
}

/// Check whether a committed pending row can be offered through this live invocation.
pub(super) fn pending_delivery_ready(
    services: &OwnerServices,
    id: &str,
    active: Option<&crate::provider::InvocationScope>,
) -> anyhow::Result<bool> {
    use crate::provider::submission::SendAttemptState;
    Ok(services
        .submissions
        .latest_input_record(services.observer.session_id(), id)?
        .is_none_or(|record| match record.delivery {
            SendAttemptState::Prepared => true,
            SendAttemptState::Cancelled => match record.steering_target() {
                Some((scope, _)) => Some(scope) != active,
                None => record.returns_to_queue(),
            },
            SendAttemptState::Sending { .. }
            | SendAttemptState::Accepted { .. }
            | SendAttemptState::Discarded => false,
        }))
}

/// Build the reserved question continuation only while its original source still owns it.
pub(super) fn pending_explicit_continuation(
    services: &OwnerServices,
) -> anyhow::Result<Option<InputMessage>> {
    let Some(input) = services.questions.explicit_continuation()? else {
        return Ok(None);
    };
    if !services
        .questions
        .workflow_continuation_is_current(&input.exchange)?
        || !directed_delivery_ready(services, input.id.as_str())?
    {
        return Ok(None);
    }
    Ok(Some(
        InputMessage::queued(crate::input::InputDraft {
            id: input.id.as_str().into(),
            text: input.instruction.label(),
            purpose: InputPurpose::ExplicitQuestionContinuation {
                exchange: input.exchange,
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        })
        .with_turn(input.instruction),
    ))
}

fn directed_delivery_ready(services: &OwnerServices, id: &str) -> anyhow::Result<bool> {
    use crate::provider::submission::SendAttemptState;
    Ok(services
        .submissions
        .latest_input_record(services.observer.session_id(), id)?
        .is_none_or(|record| {
            matches!(record.delivery, SendAttemptState::Prepared)
                || record.delivery == SendAttemptState::Cancelled && record.returns_to_queue()
        }))
}

/// Select the next one-off chat continuation after its replies have reached the delivery path.
pub(super) fn pending_continuation(
    services: &OwnerServices,
    input: &crate::input::InputSnapshot,
) -> anyhow::Result<Option<InputMessage>> {
    if services.tasks.current()?.is_some()
        || super::input_readiness::questions_block_task_work(input, &services.questions)?
    {
        return Ok(None);
    }
    if let Some(explicit) = pending_explicit_continuation(services)? {
        return Ok(Some(explicit));
    }
    let Some(exchange) = services
        .questions
        .ready_chat_continuations()?
        .into_iter()
        .next()
    else {
        return Ok(None);
    };
    let session_id = services.observer.session_id();
    let resident = services
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?
        .resident_exchange(&exchange)
        .filter(|source| source.session_id == session_id)
        .map(|source| source.prompt.clone());
    let original = match resident {
        Some(prompt) => prompt,
        None => crate::storage::HistoryReader::current(&services.root)
            .and_then(|reader| reader.exchange_opening_prompt(session_id, &exchange))
            .map_err(QuestionInputError::SourceState)?
            .ok_or(QuestionInputError::SourceMissing)?,
    };
    let turn = forge_provider_api::forge::TurnInput::new(
        forge_provider_api::forge::TurnKind::QuestionsResolved {
            original: crate::provider::parse_user_input(&original),
        },
    );
    Ok(Some(
        InputMessage::queued(crate::input::InputDraft {
            id: format!("question-continuation:{exchange}"),
            text: turn.label(),
            purpose: InputPurpose::QuestionContinuation {
                exchange_id: exchange,
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Queue,
        })
        .with_turn(turn),
    ))
}

/// Redraw the presented unfinished exchange with the question store's current rows.
///
/// A waiting `question_ask` hands a committed answer to the provider without any provider event
/// that would redraw the exchange, so the owner redraws it after each committed question change
/// and before acknowledging the change. The redraw keeps the retained session status and takes
/// no broker lock, because a caller may hold the broker while it waits for the acknowledgement.
pub(super) fn present_question_change(services: &OwnerServices) -> anyhow::Result<()> {
    let exchange_id = {
        let presentation = services
            .presentation
            .lock()
            .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
        let Some(presented) = presentation.unfinished_exchange() else {
            return Ok(());
        };
        presented.id.clone()
    };
    let questions = services.questions.exchange_questions(&exchange_id)?;
    let mut presentation = services
        .presentation
        .lock()
        .map_err(|_| anyhow::anyhow!("session presentation lock poisoned"))?;
    let Some(presented) = presentation
        .unfinished_exchange()
        .filter(|exchange| exchange.id == exchange_id)
    else {
        return Ok(());
    };
    let Some(rows) = crate::question::QuestionRows::for_exchange(presented, &questions)? else {
        return Ok(());
    };
    presentation.update_question_rows(&exchange_id, rows)
}

/// Keep normalized scheduling decisions distinct from legacy store implementation errors.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionInputError {
    #[error("question input owner is closed")]
    #[cfg(test)]
    OwnerClosed,
    #[error("question input readiness queue is full")]
    #[cfg(test)]
    QueueFull,
    #[error("question input readiness response was not observed")]
    #[cfg(test)]
    ObservationLost,
    #[error("question state is unavailable")]
    QuestionState(#[source] anyhow::Error),
    #[error("question input journal is unavailable")]
    InputState(#[source] anyhow::Error),
    #[error("question continuation source is unavailable")]
    SourceState(#[source] anyhow::Error),
    #[error("question continuation lost its original request")]
    SourceMissing,
    #[error("question notification could not be encoded")]
    Codec(#[from] serde_json::Error),
    #[error("question notification could not be retained")]
    Publication(#[from] super::publication::PublicationError),
}

impl QuestionInputError {
    /// Get the stable diagnostic code without parsing a native or store error message.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            #[cfg(test)]
            Self::OwnerClosed => "question_input_owner_closed",
            #[cfg(test)]
            Self::QueueFull => "question_input_queue_full",
            #[cfg(test)]
            Self::ObservationLost => "question_input_observation_lost",
            Self::QuestionState(_) => "question_state_unavailable",
            Self::InputState(_) => "question_input_state_unavailable",
            Self::SourceState(_) => "question_continuation_source_unavailable",
            Self::SourceMissing => "question_continuation_source_missing",
            Self::Codec(_) => "question_notification_encoding_failed",
            Self::Publication(_) => "question_notification_retention_failed",
        }
    }
}

#[cfg(test)]
mod tests {
    use super::QuestionInputs;

    /// A question change committed outside owner intake must still request outbox admission.
    #[tokio::test]
    async fn observed_question_change_requests_reconciliation() {
        let mut inputs = QuestionInputs {
            requested: false,
            ..QuestionInputs::default()
        };
        let (revision, mut changes) = tokio::sync::watch::channel(0_u64);
        let mut waiting = Box::pin(async {
            inputs.next(&mut changes).await;
            inputs.requested
        });
        assert!(futures_util::poll!(waiting.as_mut()).is_pending());
        revision.send_replace(1);
        assert!(
            waiting.await,
            "the observed change left reconciliation unrequested"
        );
    }
}
