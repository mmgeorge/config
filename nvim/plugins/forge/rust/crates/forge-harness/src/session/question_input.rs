//! Queue question replies and chat continuations as the session processes updates.

use crate::error::Context;
use forge_exchange::input::InputId;
use forge_protocol::message::SessionEvent;
use tokio::time::Instant;

use super::{SessionObserver, services::SessionServices};
use crate::{
    history::pending_messages::{PendingSource, QuestionSource},
    session::input::{InputIntent, InputKind, InputMessage},
};

/// Report the current question revision after a session update.
pub(crate) struct QuestionInputProgress {
    /// Current committed question-list revision after this update step.
    pub(crate) revision: u64,
}

/// Schedule automatic question replies and publish changed questions.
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

    /// Reconcile sent input receipts and retry failed updates after a delay.
    pub(super) fn update(
        &mut self,
        services: &SessionServices,
    ) -> Result<Option<QuestionInputProgress>, QuestionInputError> {
        if !self.requested
            || self
                .retry_at
                .is_some_and(|deadline| Instant::now() < deadline)
        {
            return Ok(None);
        }
        let result = self.reconcile(services);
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

    /// Wake on question changes or when a retry is due.
    ///
    /// A committed question change requests reconciliation in the same poll that observes it.
    /// An abandoned `question_ask` can move an answer to the outbox outside the session queue.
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
            // A closed question store produces no further changes.
            Err(_) => std::future::pending().await,
        }
    }

    /// Reconcile the outbox with the provider receipts and publish the current question revision.
    fn reconcile(
        &mut self,
        services: &SessionServices,
    ) -> Result<QuestionInputProgress, QuestionInputError> {
        retire_sent_continuation(services)?;
        let snapshot = services.observer.questions.snapshot();
        let revision = snapshot.revision;
        if self.published_revision != Some(revision) {
            services.observer.input.changed.notify_one();
            services.publications.publish_once(
                super::publication::PublicationOrigin::Questions(revision),
                SessionEvent::new(
                    services.observer.session_id().into(),
                    forge_protocol::contract::SessionEventName::QuestionsChanged,
                    snapshot,
                )?,
            )?;
            self.published_revision = Some(revision);
        }
        Ok(QuestionInputProgress { revision })
    }
}

fn retire_sent_continuation(services: &SessionServices) -> Result<(), QuestionInputError> {
    let questions = &services.observer.questions;
    let Some(input) = questions.commands.question_continuation() else {
        return Ok(());
    };
    let settled = continuation_sent(services, input.id.as_str())
        .map_err(QuestionInputError::InputState)?;
    if settled
        || !questions
            .workflow_continuation_is_current(&input.exchange)
            .map_err(QuestionInputError::QuestionState)?
    {
        questions
            .commands
            .retire_question_continuation(Some(input.id.as_str()));
    }
    Ok(())
}

fn continuation_sent(services: &SessionServices, id: &str) -> crate::error::Result<bool> {
    use crate::session::provider::submission::SubmissionStatus;
    Ok(services
        .submissions
        .latest_input_record(services.observer.session_id(), id)?
        .is_some_and(|record| match &record.send_state {
            SubmissionStatus::Accepted { .. } | SubmissionStatus::Discarded => true,
            SubmissionStatus::Cancelled => !record.returns_to_queue(),
            SubmissionStatus::Prepared | SubmissionStatus::Sending { .. } => false,
        }))
}

/// Select a committed reply under its original operation identity.
pub(super) fn pending_reply(
    services: &SessionServices,
    active: Option<&crate::session::provider::InvocationScope>,
    in_flight: impl Fn(&str) -> bool,
) -> crate::error::Result<Option<InputMessage>> {
    let observer = &services.observer;
    let pending = &observer.input.pending;
    for message in pending.snapshot() {
        let PendingSource::Question(QuestionSource {
            exchange_ids: _,
            task_id,
            message_kind,
            text,
        }) = &message.source
        else {
            continue;
        };
        if in_flight(&message.id)
            || pending.awaits_tool_confirmation(&message.id)
            || !can_send_pending(services, &message.id, active)?
        {
            continue;
        }
        let input = &message.input;
        use crate::session::questions::{ReplyContext, ReplyDisposition};
        let (reply, additional_replies) = input.replies()
            .and_then(|replies| replies.split_first())
            .context("pending question batch has no replies")?;
        let task = services.tasks.current()?;
        let disposition = observer.questions.reply_disposition(
            task_id.as_deref(),
            std::iter::once(reply).chain(additional_replies),
            ReplyContext::Direct {
                task: task.as_ref(),
                active_exchange: active.map(|scope| scope.exchange_id.as_str()),
            },
        )?;
        if !matches!(
            disposition,
            ReplyDisposition::StartTurn | ReplyDisposition::Steer
        ) {
            continue;
        }
        let question_id = reply.question_id.clone().try_into()?;
        let answer = InputMessage::queued(crate::session::input::InputDraft {
            id: InputId::new(&message.id)?,
            text: text.clone(),
            kind: InputKind::Question {
                content_revision: Some(reply.revision),
                question_id,
                task_id: task_id.clone(),
                message_kind: *message_kind,
                reply: reply.clone(),
                additional_replies: additional_replies.to_vec(),
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        });
        return Ok(Some(answer.with_turn(input.turn().clone())));
    }
    Ok(None)
}

/// A plan or exchange clarification uses its existing discussion model and exact target.
pub(super) fn pending_clarification(
    services: &SessionServices,
) -> crate::error::Result<Option<InputMessage>> {
    for pending in services.observer.input.pending.snapshot() {
        let PendingSource::Clarification { target, text, attachments } = &pending.source else {
            continue;
        };
        let message = InputMessage::queued(crate::session::input::InputDraft {
            id: InputId::new(&pending.id)?,
            text: text.clone(),
            kind: InputKind::Clarification { target: target.clone() },
            attachments: attachments.clone(),
            config: None,
            intent: InputIntent::Auto,
        })
        .with_turn(pending.input.turn().clone());
        if can_send_pending(services, message.id.as_str(), None)?
            && services.can_send(&message, false)?
        {
            return Ok(Some(message));
        }
    }
    Ok(None)
}

/// Check whether a committed pending row can be offered through this live invocation.
pub(super) fn can_send_pending(
    services: &SessionServices,
    id: &str,
    active: Option<&crate::session::provider::InvocationScope>,
) -> crate::error::Result<bool> {
    services
        .submissions
        .can_send_pending(services.observer.session_id(), id, active)
}

/// Build the reserved question continuation only while its original source still owns it.
pub(super) fn pending_explicit_continuation(
    services: &SessionServices,
) -> crate::error::Result<Option<InputMessage>> {
    let questions = &services.observer.questions;
    let Some(input) = questions.commands.question_continuation() else {
        return Ok(None);
    };
    if !questions
        .workflow_continuation_is_current(&input.exchange)?
        || !can_send_continuation(services, input.id.as_str())?
    {
        return Ok(None);
    }
    Ok(Some(
        InputMessage::queued(crate::session::input::InputDraft {
            id: input.id,
            text: input.instruction.label(),
            kind: InputKind::ExplicitQuestionContinuation {
                exchange: input.exchange,
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Auto,
        })
        .with_turn(input.instruction),
    ))
}

fn can_send_continuation(services: &SessionServices, id: &str) -> crate::error::Result<bool> {
    use crate::session::provider::submission::SubmissionStatus;
    Ok(services
        .submissions
        .latest_input_record(services.observer.session_id(), id)?
        .is_none_or(|record| {
            matches!(record.send_state, SubmissionStatus::Prepared)
                || record.send_state == SubmissionStatus::Cancelled && record.returns_to_queue()
        }))
}

/// Select the next chat continuation after its replies have been queued.
pub(super) fn pending_continuation(
    services: &SessionServices,
    input: &crate::session::input::InputSnapshot,
) -> crate::error::Result<Option<InputMessage>> {
    let observer = &services.observer;
    if services.tasks.current()?.is_some()
        || crate::session::input::questions_block_task_work(input, &observer.questions)?
    {
        return Ok(None);
    }
    if let Some(explicit) = pending_explicit_continuation(services)? {
        return Ok(Some(explicit));
    }
    let Some(exchange) = observer
        .questions
        .ready_chat_continuations()?
        .into_iter()
        .next()
    else {
        return Ok(None);
    };
    let session_id = observer.session_id();
    let cached = observer
        .timeline
        .lock()
        .map_err(|_| {
            crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
        })?
        .exchange(&exchange)
        .filter(|source| source.session_id == session_id)
        .map(|source| source.prompt.clone());
    let original = match cached {
        Some(prompt) => prompt,
        None => crate::history::ReadStore::current(&observer.data_root)
            .and_then(|reader| {
                reader
                    .exchange_opening_prompt(session_id, &exchange)
                    .map_err(forge_history::StorageError::from)
            })
            .map_err(|error| QuestionInputError::SourceState(error.into()))?
            .ok_or(QuestionInputError::SourceMissing)?,
    };
    let turn = forge_provider_api::forge::TurnInput::new(
        forge_provider_api::forge::TurnKind::QuestionsResolved {
            original: crate::session::provider::parse_user_input(&original),
        },
    );
    Ok(Some(
        InputMessage::queued(crate::session::input::InputDraft {
            id: InputId::new(format!("question-continuation:{exchange}"))?,
            text: turn.label(),
            kind: InputKind::QuestionContinuation {
                exchange_id: exchange,
            },
            attachments: Vec::new(),
            config: None,
            intent: InputIntent::Queue,
        })
        .with_turn(turn),
    ))
}

/// Redraw the unfinished exchange with the question store's current rows.
///
/// A waiting `question_ask` hands a committed answer to the provider without any provider event
/// that would redraw the exchange, so the session redraws it before acknowledging a committed
/// question change. The caller may still hold the session lock while waiting for that acknowledgement.
pub(super) fn refresh_question_rows(observer: &SessionObserver) -> crate::error::Result<()> {
    let exchange_id = {
        let timeline = observer.timeline.lock().map_err(|_| {
            crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
        })?;
        let Some(exchange) = timeline.unfinished_exchange() else {
            return Ok(());
        };
        exchange.id.clone()
    };
    let questions = observer.questions.exchange_questions(&exchange_id)?;
    let mut timeline = observer.timeline.lock().map_err(|_| {
        crate::error::HarnessError::Rejected("session timeline lock poisoned".to_owned())
    })?;
    let Some(exchange) = timeline
        .unfinished_exchange()
        .filter(|exchange| exchange.id == exchange_id)
    else {
        return Ok(());
    };
    let Some(rows) = crate::session::questions::QuestionRows::for_exchange(exchange, &questions)?
    else {
        return Ok(());
    };
    timeline.update_question_rows(&exchange_id, rows)
}

/// Keep normalized scheduling decisions distinct from legacy store implementation errors.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionInputError {
    #[error("question input owner is closed")]
    #[cfg(test)]
    SessionClosed,
    #[error("question input readiness queue is full")]
    #[cfg(test)]
    QueueFull,
    #[error("question input readiness response was not observed")]
    #[cfg(test)]
    ReplyLost,
    #[error("question state is unavailable")]
    QuestionState(#[source] crate::error::HarnessError),
    #[error("question input journal is unavailable")]
    InputState(#[source] crate::error::HarnessError),
    #[error("question continuation source is unavailable")]
    SourceState(#[source] crate::error::HarnessError),
    #[error("question continuation lost its original request")]
    SourceMissing,
    #[error("question notification could not be encoded")]
    Codec(#[from] serde_json::Error),
    #[error("question notification could not be retained")]
    Publication(#[from] super::publication::PublicationError),
}

impl From<QuestionInputError> for crate::error::HarnessError {
    fn from(error: QuestionInputError) -> Self {
        Self::External(Box::new(error))
    }
}
