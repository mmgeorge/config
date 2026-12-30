//! Keep accepted question replies queued until the provider confirms them.

use {
  super::{QuestionState, SessionQuestions},
  crate::{
    error::{Context, Result},
    history::pending::{PendingInputs, PendingMessage, PendingRemoval, PendingSource, QuestionSource},
    session::provider::ProviderInput,
  },
  std::collections::BTreeSet,
};

/// Qualify a recipient-local operation ID for the shared queue's row key.
pub(super) fn pending_key(session: &str, operation: &str) -> String {
  format!("question:{}:{session}{operation}", session.len())
}

/// Publish the queue changes only after their source transaction commits.
#[derive(Default)]
pub(super) struct PendingChanges {
  enqueued: Vec<PendingMessage>,
  removed: BTreeSet<String>,
}

impl PendingChanges {
  /// Stage removal of every queued batch that addresses the revised question.
  pub(super) fn invalidate(&mut self, inputs: &PendingInputs, question_id: &str) {
    for message in inputs.snapshot(|message| matches!(message.source, PendingSource::Question(_))) {
      if message.input.replies().is_some_and(|replies| {
        replies.iter().any(|reply| reply.question_id == question_id)
      }) {
        self.removed.insert(message.id.clone());
      }
    }
  }

  /// Apply the additions and removals after the operation commits.
  pub(super) fn publish(self, inputs: &PendingInputs) {
    for id in self.removed {
      inputs.remove(&id, PendingRemoval::Input);
    }
    for message in self.enqueued {
      inputs.publish(message);
    }
  }
}

/// Retain exact provider input until the recipient confirms acceptance.
pub(super) fn pending_changes(
  questions: &SessionQuestions,
  state: &mut QuestionState,
) -> Result<PendingChanges> {
  let session = questions.session_id.as_str();
  let mut changes = std::mem::take(&mut state.pending_changes);
  for reply in std::mem::take(&mut state.new_replies) {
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
        operation_id: reply.id,
        task_id: reply.task_id,
        message_kind: reply.kind,
        text: reply.text,
        exchange_ids,
      },
    )?;
    changes.enqueued.push(pending);
  }
  Ok(changes)
}
