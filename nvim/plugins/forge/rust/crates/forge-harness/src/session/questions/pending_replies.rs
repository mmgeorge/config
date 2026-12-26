//! Keep accepted question replies queued until the provider confirms them.

use super::{PendingQuestionReply, QuestionState, SessionQuestions};
use crate::error::{Context, Result};
use crate::history::pending_messages::{
    PendingInputs, PendingMessage, PendingSource, QuestionSource,
};
use crate::session::provider::ProviderInput;

/// Qualify a recipient-local operation ID for the shared queue's row key.
pub(super) fn pending_key(session: &str, operation: &str) -> String {
    format!("question:{}:{session}{operation}", session.len())
}

/// Publish the queue changes only after their source transaction commits.
#[derive(Default)]
pub(super) struct PendingChanges {
    enqueued: Vec<PendingMessage>,
    removed: Vec<String>,
}

impl PendingChanges {
    pub(super) fn publish(self, inputs: &PendingInputs) {
        for id in self.removed {
            inputs.remove(&id);
        }
        for message in self.enqueued {
            inputs.publish(message);
        }
    }
}

/// Read outstanding replies from the current live recipient.
pub(super) fn list(inputs: &PendingInputs) -> Result<Vec<PendingQuestionReply>> {
    let mut replies = Vec::new();
    for row in inputs.snapshot() {
        let PendingSource::Question(QuestionSource {
            task_id,
            message_kind: kind,
            text,
            exchange_ids: _,
        }) = &row.source
        else {
            continue;
        };
        let (reply, additional_replies) = row
            .input
            .replies()
            .and_then(|replies| replies.split_first())
            .context("pending question batch has no replies")?;
        let prefix = pending_key(&row.recipient_session_id, "");
        let id = row
            .id
            .strip_prefix(&prefix)
            .context("pending question reply changed recipient")?;
        replies.push(PendingQuestionReply {
            id: id.to_owned(),
            question_id: reply.question_id.clone().try_into()?,
            task_id: task_id.clone(),
            kind: *kind,
            text: text.clone(),
            reply: reply.clone(),
            additional_replies: additional_replies.to_vec(),
        });
    }
    Ok(replies)
}

/// Retain exact provider input until the recipient confirms acceptance.
pub(super) fn pending_changes(
    questions: &SessionQuestions,
    state: &QuestionState,
) -> Result<PendingChanges> {
    let session = questions.session_id.as_str();
    let mut changes = PendingChanges::default();
    let retained: std::collections::HashSet<_> = state
        .pending_replies
        .iter()
        .map(|reply| reply.id.as_str())
        .collect();
    for id in &state.original_replies {
        if !retained.contains(id.as_str()) {
            let key = pending_key(session, id);
            changes.removed.push(key);
        }
    }
    for reply in &state.pending_replies {
        if !state.original_replies.contains(&reply.id) {
            let mut exchange_ids = Vec::new();
            let mut seen = std::collections::HashSet::new();
            for response in std::iter::once(&reply.reply).chain(&reply.additional_replies) {
                let index = questions
                    .position(&response.question_id)
                    .context("queued question reply has no originating exchange")?;
                let exchange = state.snapshot.questions[index].exchange_id.as_str();
                if seen.insert(exchange) {
                    exchange_ids.push(exchange.to_owned());
                }
            }
            let pending = PendingMessage::prepare_question(
                pending_key(session, &reply.id),
                session.to_owned(),
                &ProviderInput::question_replies(&reply.reply, &reply.additional_replies),
                QuestionSource {
                    task_id: reply.task_id.clone(),
                    message_kind: reply.kind,
                    text: reply.text.clone(),
                    exchange_ids,
                },
            )?;
            changes.enqueued.push(pending);
        }
    }
    Ok(changes)
}
