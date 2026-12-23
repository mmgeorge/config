//! Store current question state and keyed operation receipts.

use crate::error::Result;
use rusqlite::{Connection, Transaction};

use super::{QuestionId, QuestionOutbox, QuestionRuntime, QuestionSnapshot, QuestionState};
use crate::history::event_questions;
use crate::history::pending_messages::{PendingInbox, PendingMessage};

mod event;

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
    pub(super) fn publish(self, inbox: Option<&PendingInbox>) {
        let Some(inbox) = inbox else { return };
        for id in self.removed {
            inbox.remove(&id);
        }
        for message in self.enqueued {
            inbox.publish(message);
        }
    }
}

/// Record the digest and committed revision of a question mutation.
pub(super) struct OperationReceipt {
    request_digest: String,
    committed_revision: u64,
}

impl OperationReceipt {
    pub(super) fn matches(&self, request: &str) -> bool {
        self.request_digest == request_digest(request)
    }
}

fn request_digest(request: &str) -> String {
    let hash = crate::session::planning::digest(request.as_bytes());
    if serde_json::from_str::<super::TargetedClarification>(request).is_ok()
        || serde_json::from_str::<super::QuestionCommand>(request)
            .is_ok_and(|command| matches!(command.action, super::QuestionAction::Clarify { .. }))
    {
        return format!("clarification:{hash}");
    }
    hash
}

/// Load the question controller's current records and delivery metadata together.
pub(super) fn load_state(
    inbox: Option<&PendingInbox>,
    runtime: QuestionRuntime,
    snapshot: QuestionSnapshot,
) -> Result<QuestionState> {
    let replies = pending_replies(inbox)?;
    Ok(QuestionState {
        original_questions: snapshot.questions.clone(),
        original_replies: replies.iter().map(|message| message.id.clone()).collect(),
        snapshot,
        outbox: replies,
        runtime,
        ..QuestionState::default()
    })
}

/// Read the full current question list without deserializing delivery or wait metadata.
pub(super) fn snapshot(connection: &Connection, session_id: &str) -> Result<QuestionSnapshot> {
    let read = connection
        .is_autocommit()
        .then(|| connection.unchecked_transaction())
        .transpose()?;
    event::snapshot(read.as_deref().unwrap_or(connection), session_id)
}

/// Read outstanding replies from the current live recipient.
pub(super) fn pending_replies(inbox: Option<&PendingInbox>) -> Result<Vec<QuestionOutbox>> {
    if let Some(inbox) = inbox {
        let snapshot = inbox.snapshot();
        return event::pending_replies(snapshot.iter().map(AsRef::as_ref));
    }
    Ok(Vec::new())
}

/// Read one exact committed request by its session and operation identity.
pub(super) fn operation(
    connection: &Connection,
    session_id: &str,
    operation_id: &str,
) -> Result<Option<OperationReceipt>> {
    event::operation(connection, session_id, operation_id)
}

/// Return the current snapshot after validating the receipt's commit boundary.
pub(super) fn replay_current(
    connection: &Connection,
    session_id: &str,
    receipt: &OperationReceipt,
) -> Result<QuestionSnapshot> {
    let current = snapshot(connection, session_id)?;
    crate::error::ensure!(
        current.revision >= receipt.committed_revision,
        "question receipt is ahead of its session revision"
    );
    Ok(current)
}

/// Get the original ordered identities derived from the creation operation.
pub(super) fn created_questions(
    connection: &Connection,
    session_id: &str,
    exchange_id: &str,
    operation_id: &str,
    count: usize,
) -> Result<Vec<QuestionId>> {
    let mut ids = Vec::with_capacity(count);
    for position in 0..count {
        let id = QuestionId::for_operation(operation_id, position);
        if event_questions::has_owned_question(connection, session_id, exchange_id, &id)? {
            ids.push(id);
        }
    }
    Ok(ids)
}

/// Commit the request identity and its response reference in the question transaction.
pub(super) fn record_operation(
    transaction: &Transaction<'_>,
    session_id: &str,
    operation_id: &str,
    request: &str,
    revision: u64,
) -> Result<()> {
    event::record_operation(transaction, session_id, operation_id, request, revision)
}

/// Store the new controller head and the question records changed at its revision.
pub(super) fn save(
    transaction: &Connection,
    session_id: &str,
    state: &QuestionState,
) -> Result<PendingChanges> {
    event::save(
        transaction,
        session_id,
        state,
        crate::session::provider::retry::now_ms(),
    )
}
