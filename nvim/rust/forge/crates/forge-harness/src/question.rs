//! Durable user decisions independent of provider exchanges and workflow phases.

mod batch;
mod journal;
pub(crate) use batch::QuestionBatch;

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet};
use std::path::Path;
use std::sync::{Arc, Mutex};

use anyhow::{Context, Result, ensure};
use rusqlite::{Connection, OptionalExtension, TransactionBehavior};
use serde::{Deserialize, Serialize};

/// Disposable question-record format validated before session owners start.
pub(crate) const FORMAT_VERSION: u32 = crate::storage::state::VERSION;

/// Identify one question without confusing it with an exchange or task.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(try_from = "String", into = "String")]
pub(crate) struct QuestionId(String);

impl TryFrom<String> for QuestionId {
    type Error = anyhow::Error;

    fn try_from(value: String) -> Result<Self> {
        ensure!(!value.trim().is_empty(), "question identity is empty");
        Ok(Self(value))
    }
}

impl From<QuestionId> for String {
    fn from(value: QuestionId) -> Self {
        value.0
    }
}

impl QuestionId {
    /// Get the transport representation of this identity.
    pub(crate) fn as_str(&self) -> &str {
        &self.0
    }

    /// Get the group and ordinal encoded by a question creation operation.
    pub(crate) fn operation_group(&self) -> Option<(&str, usize)> {
        let (group, ordinal) = self.0.rsplit_once(':')?;
        if group.len() == 64 && group.bytes().all(|byte| byte.is_ascii_hexdigit()) {
            return Some((group, ordinal.parse().ok()?));
        }
        None
    }

    /// Derive a question identity from its host-owned operation and position.
    fn for_operation(operation_id: &str, index: usize) -> Self {
        Self(format!(
            "{}:{index}",
            crate::plan::digest(operation_id.as_bytes())
        ))
    }
}

/// Specify whether unresolved input blocks execution.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum QuestionRequirement {
    #[default]
    Optional,
    Required,
}

/// Select whether an answer resumes a waiting tool or enters the input journal.
#[derive(Clone, Copy, Debug, Default, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum QuestionDelivery {
    #[default]
    Message,
    ToolResult,
}

/// Describe a choice independently of its user-visible label.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionOption {
    pub(crate) id: String,
    pub(crate) label: String,
    pub(crate) description: String,
    #[serde(default)]
    pub(crate) recommended: bool,
}

/// Describe model input before Harness assigns canonical identities.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionDraft {
    pub(crate) header: String,
    pub(crate) question: String,
    #[serde(default)]
    pub(crate) requirement: QuestionRequirement,
    #[serde(default)]
    pub(crate) options: Vec<crate::plan::PlanQuestionOption>,
}

/// Preserve one immutable version of a question's wording and choices.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionContent {
    pub(crate) revision: u64,
    pub(crate) header: String,
    pub(crate) question: String,
    pub(crate) options: Vec<QuestionOption>,
}

/// Preserve an explicit user answer without treating a recommendation as consent.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(crate) enum QuestionAnswer {
    Selected {
        option_id: String,
        feedback: Option<String>,
    },
    Other {
        text: String,
    },
}

/// Record why a question no longer needs an answer.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(crate) enum QuestionResolution {
    Pending,
    Answered {
        answer: QuestionAnswer,
        message_id: String,
    },
    Dismissed,
    Withdrawn {
        reason: String,
    },
    Retired {
        reason: String,
    },
}

/// Distinguish clarification from decisions and later corrections.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub(crate) enum QuestionMessageKind {
    Clarification,
    Reply,
    Answer,
    Correction,
}

/// Preserve an attributed discussion item and its delivery identity.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionMessage {
    pub(crate) id: String,
    pub(crate) kind: QuestionMessageKind,
    pub(crate) text: String,
    pub(crate) reply_to: Option<String>,
}

/// Retain a question across exchanges while keeping its original task attribution.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionRecord {
    pub(crate) id: QuestionId,
    pub(crate) exchange_id: String,
    pub(crate) task_id: Option<String>,
    pub(crate) phase: Option<crate::task::TaskPhase>,
    pub(crate) requirement: QuestionRequirement,
    /// Answer destination chosen when the question was created.
    #[serde(default)]
    pub(crate) delivery: QuestionDelivery,
    pub(crate) content: QuestionContent,
    pub(crate) previous: Vec<QuestionContent>,
    pub(crate) resolution: QuestionResolution,
    pub(crate) discussion: Vec<QuestionMessage>,
}

impl QuestionRecord {
    /// Check whether this question still needs a decision.
    pub(crate) fn pending(&self) -> bool {
        matches!(self.resolution, QuestionResolution::Pending)
    }
}

/// Publish the authoritative question list independently of transient execution state.
#[derive(Clone, Debug, Default, Deserialize, Serialize)]
pub(crate) struct QuestionSnapshot {
    pub(crate) revision: u64,
    pub(crate) questions: Vec<QuestionRecord>,
}

impl QuestionSnapshot {
    /// Capture open question identities and current wording for the next provider message.
    pub(crate) fn prompt_questions(&self) -> forge_provider_api::forge::PendingQuestions {
        use forge_provider_api::forge::{PendingQuestion, PendingQuestions, QuestionOption};
        PendingQuestions {
            questions: self
                .questions
                .iter()
                .filter(|question| question.pending())
                .map(|question| PendingQuestion {
                    id: question.id.as_str().to_owned(),
                    revision: Some(question.content.revision),
                    header: question.content.header.clone(),
                    question: question.content.question.clone(),
                    options: question
                        .content
                        .options
                        .iter()
                        .map(|option| QuestionOption {
                            label: option.label.clone(),
                            description: option.description.clone(),
                            recommended: option.recommended,
                        })
                        .collect(),
                    allow_freeform: true,
                    answer: None,
                })
                .collect(),
        }
    }

    /// Preserve the turn's required-input stop even after a fast answer resolves the gate.
    pub(crate) fn required_in_exchange(&self, exchange_id: &str) -> bool {
        self.questions.iter().any(|question| {
            question.exchange_id == exchange_id
                && question.requirement == QuestionRequirement::Required
                && question.delivery == QuestionDelivery::Message
        })
    }

    /// Check the required-input gate without interpreting optional questions as waits.
    pub(crate) fn required_pending(&self) -> bool {
        self.questions.iter().any(|question| {
            question.pending() && question.requirement == QuestionRequirement::Required
        })
    }
}

/// Address one revision and make duplicate mutations safely repeatable.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionCommand {
    pub(crate) operation_id: String,
    pub(crate) question_id: QuestionId,
    pub(crate) revision: u64,
    pub(crate) action: QuestionAction,
    /// File paths selected explicitly for this reply.
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) attachments: Vec<crate::attachment::AttachmentSelection>,
}

impl QuestionCommand {
    fn prepare_prompt(
        &mut self,
        controller: &QuestionController,
        connection: &Connection,
    ) -> Result<()> {
        let text = match &mut self.action {
            QuestionAction::Answer {
                answer: QuestionAnswer::Other { text },
            }
            | QuestionAction::Clarify { text }
            | QuestionAction::Correct { text } => text,
            QuestionAction::Answer {
                answer: QuestionAnswer::Selected { feedback: Some(text), .. },
            } if !text.trim().is_empty() => text,
            _ if self.attachments.is_empty() => return Ok(()),
            _ => anyhow::bail!("only freeform question replies accept attachments"),
        };
        if matches!(crate::provider::parse_user_input(text), forge_provider_api::PromptInput::Skill { .. }) {
            let provider: String = connection.query_row(
                "SELECT provider FROM session WHERE id = ?1 AND deleted = 0",
                [&controller.session_id],
                |row| row.get(0),
            )?;
            *text = crate::skill::expand_text_prompt(
                &controller.data_root, &controller.workspace.to_string_lossy(),
                &controller.session_id, &provider, text,
            )?;
        }
        let references = crate::attachment::render_source_references(
            &controller.workspace,
            std::mem::take(&mut self.attachments),
        )?;
        if !references.is_empty() {
            if !text.trim().is_empty() {
                text.push_str("\n\n");
            }
            text.push_str(&references);
        }
        Ok(())
    }
}

/// Limit each mutation to its meaningful payload.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub(crate) enum QuestionAction {
    Answer { answer: QuestionAnswer },
    Clarify { text: String },
    Correct { text: String },
    Dismiss,
    Reply { message_id: String, text: String },
    Revise { draft: QuestionDraft },
    Withdraw { reason: String },
}

/// Keep independently submitted replies separate while grouping one completed decision set.
enum ReplyGrouping {
    Individual,
    ByTask,
}

/// Retain the exact committed user reply until its provider receipt confirms delivery.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionOutbox {
    pub(crate) id: String,
    pub(crate) question_id: QuestionId,
    pub(crate) task_id: Option<String>,
    pub(crate) kind: QuestionMessageKind,
    pub(crate) text: String,
    pub(crate) reply: forge_provider_api::QuestionReply,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub(crate) additional_replies: Vec<forge_provider_api::QuestionReply>,
}

/// Preserve the one-off input authorized by an explicit question Continue.
#[derive(Clone, Debug, Deserialize, Serialize)]
pub(crate) struct QuestionContinuationInput {
    pub(crate) id: crate::exchange::command::InputId,
    pub(crate) exchange: crate::exchange::command::ExchangeContinuationSelection,
    pub(crate) instruction: forge_provider_api::forge::TurnInput,
}

#[derive(Deserialize, Serialize)]
struct TargetedClarification {
    message: crate::input::InputMessage,
}

#[derive(Default, Deserialize, Serialize)]
struct QuestionState {
    #[serde(skip)]
    snapshot: QuestionSnapshot,
    #[serde(skip)]
    changed_questions: BTreeSet<usize>,
    #[serde(skip)]
    opening_tool: Option<crate::exchange::QuestionToolCall>,
    outbox: Vec<QuestionOutbox>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    explicit_continuation: Option<QuestionContinuationInput>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    clarification_outbox: Vec<crate::input::InputMessage>,
    /// Exact completed tool-wait answers, keyed by their immutable ordered question identities.
    #[serde(default)]
    wait_results: BTreeMap<String, Vec<QuestionRecord>>,
    chat_continuation: BTreeMap<String, ChatContinuation>,
    cancelled_exchanges: BTreeSet<String>,
    /// Canonical answer/correction messages already returned to a live tool observer.
    #[serde(default)]
    observed_tool_messages: BTreeSet<String>,
}

/// Drain historical question deliveries and clear authority to continue interrupted work.
pub(crate) fn recover_deliveries(
    connection: &Connection,
    session_id: &str,
    mut retain: impl FnMut(&str, &str) -> Result<()>,
) -> Result<()> {
    let mut state = journal::load_state(connection, session_id)?;
    if state.outbox.is_empty() && state.clarification_outbox.is_empty()
        && state.explicit_continuation.is_none() && state.chat_continuation.is_empty()
    {
        return Ok(());
    }
    for reply in state.outbox.drain(..) {
        retain(&reply.id, &serde_json::to_string(&reply)?)?;
    }
    for message in state.clarification_outbox.drain(..) {
        if let Some(input) = message.turn() {
            retain(&message.id, &serde_json::to_string(input)?)?;
        }
    }
    state.explicit_continuation = None;
    state.chat_continuation.clear();
    advance_revision(&mut state)?;
    journal::save(connection, session_id, &state)
}

/// Retain one automatic continuation for an interrupted chat request.
#[derive(Clone, Copy, Deserialize, PartialEq, Serialize)]
enum ChatContinuation {
    Waiting,
    Admitted,
    Completed,
    Cancelled,
}

/// Distinguish work that can resume from a read-only question discussion.
pub(crate) enum QuestionOrigin<'task> {
    Chat,
    Task(&'task crate::task::Task),
    Discussion(Option<&'task crate::task::Task>),
    Tool(Option<&'task crate::task::Task>),
}

impl QuestionOrigin<'_> {
    /// Get task attribution without granting discussion a continuation.
    fn task(&self) -> Option<&crate::task::Task> {
        match self {
            Self::Chat => None,
            Self::Task(task) => Some(task),
            Self::Discussion(task) | Self::Tool(task) => *task,
        }
    }
}

/// Distinguish immutable creation conflicts from unavailable or incomplete durable receipts.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionCreationReplayError {
    /// The authenticated call identity already carries different creation input.
    #[error("question call identity was reused for different input")]
    IdentityConflict,
    /// The stored creation record no longer has every promised question identity.
    #[error("question creation receipt is incomplete")]
    Incomplete,
    /// The question journal could not be read or encoded.
    #[error("question creation receipt is unavailable")]
    State(#[source] anyhow::Error),
}

/// Serialize question changes in their own transaction, without an execution lock.
pub(crate) struct QuestionController {
    /// The state root's history writer; every question statement runs on its connection.
    writer: crate::storage::writer::HistoryWriter,
    /// Each guard registers once per ID; repeated IDs represent independently owned waits.
    waiting: Mutex<Vec<QuestionId>>,
    session_id: String,
    data_root: std::path::PathBuf,
    workspace: std::path::PathBuf,
    pub(crate) changed: tokio::sync::watch::Sender<u64>,
}

impl QuestionController {
    /// Create a controller using the session database's durable SQLite policy.
    #[cfg(test)]
    pub(crate) fn open(root: &Path, session_id: &str) -> Result<Self> {
        Self::open_for_workspace(root, session_id, root)
    }

    /// Create a controller bound to the question owner's workspace.
    pub(crate) fn open_for_workspace(root: &Path, session_id: &str, workspace: &Path) -> Result<Self> {
        let writer = crate::storage::writer::HistoryWriter::for_root(root)?;
        Ok(Self {
            writer,
            waiting: Mutex::new(Vec::new()),
            session_id: session_id.into(),
            data_root: root.to_owned(),
            workspace: workspace.to_owned(),
            changed: tokio::sync::watch::channel(0).0,
        })
    }

    /// Get current durable questions, including answers and discussion history.
    pub(crate) fn snapshot(&self) -> Result<QuestionSnapshot> {
        let connection = self.writer.connection()?;
        journal::snapshot(&connection, &self.session_id)
    }

    /// Get the current question records owned by one exchange for live projection.
    pub(crate) fn exchange_questions(&self, exchange_id: &str) -> Result<Vec<QuestionRecord>> {
        let connection = self.writer.connection()?;
        journal::exchange_questions(&connection, &self.session_id, exchange_id)
    }

    /// Keep an exchange open while a required decision or its detached answer needs a turn.
    pub(crate) fn has_required_exchange_work(
        &self,
        exchange_id: &str,
        delivered: &[forge_provider_api::QuestionReply],
    ) -> Result<bool> {
        let connection = self.writer.connection()?;
        let transaction = connection.unchecked_transaction()?;
        let questions = journal::exchange_questions(&transaction, &self.session_id, exchange_id)?;
        let required = questions
            .iter()
            .filter(|question| question.requirement == QuestionRequirement::Required);
        if required.clone().any(QuestionRecord::pending) {
            return Ok(true);
        }
        let mut detached = required
            .filter(|question| question.delivery == QuestionDelivery::ToolResult)
            .peekable();
        if detached.peek().is_none() {
            return Ok(false);
        }
        let (_, state) = journal::continuation_state(&transaction, &self.session_id)?;
        Ok(!state.cancelled_exchanges.contains(exchange_id)
            && detached.any(|question| {
                state.outbox.iter().any(|message| {
                    message.kind == QuestionMessageKind::Answer
                        && std::iter::once(&message.reply)
                            .chain(&message.additional_replies)
                            .any(|reply| {
                                reply.question_id == question.id.as_str()
                                    && !delivered.contains(reply)
                            })
                })
            }))
    }

    /// Get committed replies that have not yet been acknowledged by the provider.
    pub(crate) fn outbox(&self) -> Result<Vec<QuestionOutbox>> {
        let connection = self.writer.connection()?;
        Ok(journal::continuation_state(&connection, &self.session_id)?
            .1
            .outbox)
    }

    /// Read the durable result of a clarification submitted through targeted input intake.
    pub(crate) fn has_clarification_operation(&self, id: &str) -> Result<bool> {
        let connection = self.writer.connection()?;
        let Some(receipt) = journal::operation(&connection, &self.session_id, id)? else {
            return Ok(false);
        };
        Ok(
            serde_json::from_str::<TargetedClarification>(&receipt.request).is_ok()
                || serde_json::from_str::<QuestionCommand>(&receipt.request)
                    .is_ok_and(|command| matches!(command.action, QuestionAction::Clarify { .. })),
        )
    }

    /// Commit a plan or exchange clarification and its retry receipt in the question ledger.
    pub(crate) fn submit_targeted_clarification(
        &self,
        operation_id: &str,
        message: &crate::input::InputMessage,
    ) -> Result<()> {
        let request = serde_json::to_string(&TargetedClarification {
            message: message.clone(),
        })?;
        let mut connection = self.writer.connection()?;
        let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(receipt) = journal::operation(&transaction, &self.session_id, operation_id)? {
            ensure!(
                receipt.request == request,
                "clarification operation was reused with different input"
            );
            return Ok(());
        }
        let mut state = journal::load_state(&transaction, &self.session_id)?;
        ensure!(
            !state
                .clarification_outbox
                .iter()
                .any(|entry| entry.id == message.id),
            "clarification input identity is already in use",
        );
        state.clarification_outbox.push(message.clone());
        let revision = advance_revision(&mut state)?;
        journal::save(&transaction, &self.session_id, &state)?;
        journal::record_operation(
            &transaction,
            &self.session_id,
            operation_id,
            &request,
            revision,
        )?;
        transaction.commit()?;
        self.changed.send_replace(revision);
        Ok(())
    }

    pub(crate) fn clarification_outbox(&self) -> Result<Vec<crate::input::InputMessage>> {
        let connection = self.writer.connection()?;
        Ok(journal::continuation_state(&connection, &self.session_id)?
            .1
            .clarification_outbox)
    }

    pub(crate) fn retire_targeted_clarification(&self, id: &str) -> Result<()> {
        self.update(|state| {
            state
                .clarification_outbox
                .retain(|message| message.id != id);
            Ok(())
        })
    }

    /// Replies retained by a Stop can join the next turn once it accepts steering.
    pub(crate) fn outbox_for_delivery(&self, can_steer: bool) -> Result<Vec<QuestionOutbox>> {
        if can_steer {
            return self.outbox();
        }
        let connection = self.writer.connection()?;
        let (_, mut state) = journal::continuation_state(&connection, &self.session_id)?;
        if state.outbox.is_empty() || state.cancelled_exchanges.is_empty() {
            return Ok(state.outbox);
        }
        let snapshot = journal::snapshot(&connection, &self.session_id)?;
        state.outbox.retain(|message| {
            !snapshot.questions.iter().any(|question| {
                question.id == message.question_id
                    && state.cancelled_exchanges.contains(&question.exchange_id)
            })
        });
        Ok(state.outbox)
    }

    /// Reject queued answer delivery after its originating execution was cancelled.
    pub(crate) fn delivery_is_current(&self, id: &QuestionId) -> Result<bool> {
        let connection = self.writer.connection()?;
        let state = journal::load_state(&connection, &self.session_id)?;
        let Some(question) = state
            .snapshot
            .questions
            .iter()
            .find(|question| question.id == *id)
        else {
            return Ok(false);
        };
        if state.cancelled_exchanges.contains(&question.exchange_id)
            || matches!(question.resolution, QuestionResolution::Retired { .. })
        {
            return Ok(false);
        }
        Ok(task_attribution_is_current(
            &connection,
            &self.session_id,
            question.task_id.as_deref(),
        )?)
    }

    /// Remove the reply after its provider receipt confirms acceptance.
    pub(crate) fn admitted(&self, id: &str) -> Result<()> {
        self.update(|state| {
            state.outbox.retain(|message| message.id != id);
            Ok(())
        })
    }

    /// Reserve exact question work in the same transaction that consumes its question set.
    pub(crate) fn reserve_explicit_continuation(
        transaction: &rusqlite::Transaction<'_>,
        session_id: &str,
        input: QuestionContinuationInput,
    ) -> Result<()> {
        let mut state = journal::load_state(transaction, session_id)?;
        ensure!(
            state.explicit_continuation.is_none(),
            "an explicit question continuation already awaits delivery",
        );
        state.explicit_continuation = Some(input);
        advance_revision(&mut state)?;
        journal::save(transaction, session_id, &state)
    }

    pub(crate) fn explicit_continuation(&self) -> Result<Option<QuestionContinuationInput>> {
        let connection = self.writer.connection()?;
        Ok(journal::continuation_state(&connection, &self.session_id)?
            .1
            .explicit_continuation)
    }

    /// Retire only the exact question continuation that settled or lost its authority.
    pub(crate) fn retire_explicit_continuation(&self, id: &str) -> Result<()> {
        self.update(|state| {
            if state
                .explicit_continuation
                .as_ref()
                .is_some_and(|input| input.id.as_str() == id)
            {
                state.explicit_continuation = None;
            }
            Ok(())
        })
    }

    /// Get interrupted chat requests whose required decisions are all resolved.
    pub(crate) fn ready_chat_continuations(&self) -> Result<Vec<String>> {
        let connection = self.writer.connection()?;
        let (required_pending, state) = journal::continuation_state(&connection, &self.session_id)?;
        if required_pending || !state.outbox.is_empty() {
            return Ok(Vec::new());
        }
        Ok(state
            .chat_continuation
            .iter()
            .filter(|(_, continuation)| matches!(continuation, ChatContinuation::Waiting))
            .map(|(exchange_id, _)| exchange_id.clone())
            .collect())
    }

    /// Acknowledge durable admission without replaying the chat continuation after restart.
    pub(crate) fn chat_continuation_admitted(&self, exchange_id: &str) -> Result<()> {
        self.update(|state| {
            let continuation = state
                .chat_continuation
                .get_mut(exchange_id)
                .context("chat continuation is missing")?;
            if matches!(continuation, ChatContinuation::Waiting) {
                *continuation = ChatContinuation::Admitted;
            }
            Ok(())
        })
    }

    /// Keep completed work distinct from a queued continuation that cancellation can revoke.
    pub(crate) fn chat_continuation_completed(&self, exchange_id: &str) -> Result<()> {
        self.update(|state| {
            let continuation = state
                .chat_continuation
                .get_mut(exchange_id)
                .context("chat continuation is missing")?;
            *continuation = ChatContinuation::Completed;
            Ok(())
        })
    }

    /// Reject already queued work after its owning chat request was cancelled.
    pub(crate) fn chat_continuation_is_current(&self, exchange_id: &str) -> Result<bool> {
        let connection = self.writer.connection()?;
        Ok(matches!(
            journal::load_state(&connection, &self.session_id)?
                .chat_continuation
                .get(exchange_id),
            Some(ChatContinuation::Waiting | ChatContinuation::Admitted)
        ))
    }

    /// Revalidate immutable taskless continuation authority before any queued input is delivered.
    pub(crate) fn workflow_continuation_is_current(
        &self,
        selection: &crate::exchange::command::ExchangeContinuationSelection,
    ) -> Result<bool> {
        let connection = self.writer.connection()?;
        {
            return crate::storage::event_questions::continuation_current(
                &connection,
                &self.session_id,
                selection,
            );
        }
    }

    /// Revoke cancelled chat continuations while keeping optional questions answerable.
    ///
    /// Returns the required questions this retired, whose waiting tool can no longer return an
    /// answer; the provider keeps no pending tool call once its turn has stopped.
    pub(crate) fn cancel_chat(&self, active_exchange: Option<&str>) -> Result<Vec<QuestionRecord>> {
        self.cancel_chat_with_replies(active_exchange, false)
    }

    pub(crate) fn interrupt_chat(&self, active_exchange: &str) -> Result<Vec<QuestionRecord>> {
        self.cancel_chat_with_replies(Some(active_exchange), true)
    }

    fn cancel_chat_with_replies(
        &self,
        active_exchange: Option<&str>,
        preserve_replies: bool,
    ) -> Result<Vec<QuestionRecord>> {
        self.update(|state| {
            state.explicit_continuation = None;
            if !preserve_replies {
                state.clarification_outbox.clear();
            }
            let mut cancelled = std::collections::BTreeSet::new();
            for (exchange_id, continuation) in &mut state.chat_continuation {
                if matches!(
                    continuation,
                    ChatContinuation::Waiting | ChatContinuation::Admitted
                ) {
                    cancelled.insert(exchange_id.clone());
                    *continuation = ChatContinuation::Cancelled;
                }
            }
            if let Some(exchange_id) = active_exchange {
                cancelled.insert(exchange_id.to_owned());
            }
            state.cancelled_exchanges.extend(cancelled.iter().cloned());
            let mut retired = std::collections::BTreeSet::new();
            let mut unanswered = Vec::new();
            for (position, question) in state.snapshot.questions.iter_mut().enumerate() {
                if cancelled.contains(&question.exchange_id) {
                    retired.insert(question.id.as_str().to_owned());
                    if question.requirement == QuestionRequirement::Required && question.pending() {
                        question.resolution = QuestionResolution::Retired {
                            reason: "The owning chat request was cancelled".into(),
                        };
                        state.changed_questions.insert(position);
                        unanswered.push(question.clone());
                    }
                }
            }
            if !preserve_replies {
                state
                    .outbox
                    .retain(|message| !retired.contains(message.question_id.as_str()));
            }
            Ok(unanswered)
        })
    }

    /// Replay a committed question mutation without requiring the originating invocation to remain live.
    pub(crate) fn replay_mutation(
        &self,
        command: &QuestionCommand,
    ) -> std::result::Result<Option<QuestionSnapshot>, QuestionCreationReplayError> {
        self.replay_operation(
            &command.operation_id,
            serde_json::to_string(command)
                .map_err(|error| QuestionCreationReplayError::State(error.into()))?,
        )
    }

    /// Replay a complete batch before considering fresh mutation authority.
    pub(crate) fn replay_batch(
        &self,
        batch: &QuestionBatch,
    ) -> std::result::Result<Option<QuestionSnapshot>, QuestionCreationReplayError> {
        self.replay_operation(
            batch.operation_id(),
            serde_json::to_string(batch)
                .map_err(|error| QuestionCreationReplayError::State(error.into()))?,
        )
    }

    /// Compare the original request with its durable result receipt.
    fn replay_operation(
        &self,
        operation_id: &str,
        encoded: String,
    ) -> std::result::Result<Option<QuestionSnapshot>, QuestionCreationReplayError> {
        let connection = self
            .writer
            .connection()
            .map_err(QuestionCreationReplayError::State)?;
        let transaction = connection
            .unchecked_transaction()
            .map_err(|error| QuestionCreationReplayError::State(error.into()))?;
        let Some(receipt) = journal::operation(&transaction, &self.session_id, operation_id)
            .map_err(QuestionCreationReplayError::State)?
        else {
            return Ok(None);
        };
        if receipt.request != encoded {
            return Err(QuestionCreationReplayError::IdentityConflict);
        }
        journal::replay(&transaction, &self.session_id, receipt.revision)
            .map(Some)
            .map_err(QuestionCreationReplayError::State)
    }

    /// Replay an immutable creation receipt without validating live execution or publishing again.
    pub(crate) fn replay_creation(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: &[QuestionDraft],
    ) -> std::result::Result<Option<Vec<QuestionId>>, QuestionCreationReplayError> {
        let connection = self
            .writer
            .connection()
            .map_err(QuestionCreationReplayError::State)?;
        let transaction = connection
            .unchecked_transaction()
            .map_err(|error| QuestionCreationReplayError::State(error.into()))?;
        let Some(receipt) = journal::operation(&transaction, &self.session_id, operation_id)
            .map_err(QuestionCreationReplayError::State)?
        else {
            return Ok(None);
        };
        let request = creation_request(exchange_id, &origin, drafts)
            .map_err(QuestionCreationReplayError::State)?;
        if receipt.request != request {
            return Err(QuestionCreationReplayError::IdentityConflict);
        }
        let ids = journal::created_questions(
            &transaction,
            &self.session_id,
            exchange_id,
            receipt.revision,
        )
        .map_err(QuestionCreationReplayError::State)?;
        if !creation_matches(&ids, operation_id, drafts.len()) {
            return Err(QuestionCreationReplayError::Incomplete);
        }
        Ok(Some(ids))
    }

    /// Attach an answer observer to an existing creation without mutating its durable questions.
    pub(crate) fn replay_tool_wait(
        self: &Arc<Self>,
        ids: Vec<QuestionId>,
    ) -> Result<LocalQuestionWait> {
        let changed = self.changed.subscribe();
        let result = self.wait_result(&ids)?;
        self.waiting
            .lock()
            .map_err(|_| anyhow::anyhow!("question wait registry poisoned"))?
            .extend(ids.iter().cloned());
        Ok(LocalQuestionWait {
            observation: Some(QuestionWaitObservation {
                controller: self.clone(),
                ids,
                changed,
                result,
            }),
        })
    }

    /// Read a completed wait result without replacing it with later answers or corrections.
    fn wait_result(
        &self,
        ids: &[QuestionId],
    ) -> std::result::Result<Option<Vec<QuestionRecord>>, QuestionWaitError> {
        let connection = self
            .writer
            .connection()
            .map_err(|_| QuestionWaitError::StateUnavailable)?;
        let state =
            journal::load_state(&connection, &self.session_id).map_err(QuestionWaitError::State)?;
        let key = wait_result_key(ids)?;
        if let Some(result) = state.wait_results.get(&key) {
            return Ok(Some(result.clone()));
        }
        if state
            .snapshot
            .questions
            .iter()
            .filter(|question| ids.contains(&question.id))
            .any(|question| {
                question
                    .discussion
                    .iter()
                    .any(|message| state.observed_tool_messages.contains(&message.id))
            })
        {
            return Err(QuestionWaitError::LegacyResultUnavailable);
        }
        Ok(None)
    }

    /// Append questions atomically before acknowledging the model tool call.
    pub(crate) fn ask(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: Vec<QuestionDraft>,
    ) -> Result<Vec<QuestionId>> {
        self.ask_with_tool(operation_id, exchange_id, origin, drafts, None)
    }

    pub(crate) fn ask_with_tool(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: Vec<QuestionDraft>,
        call: Option<&crate::exchange::QuestionToolCall>,
    ) -> Result<Vec<QuestionId>> {
        ensure!(
            !operation_id.trim().is_empty() && !exchange_id.trim().is_empty(),
            "question operation and exchange identities are required"
        );
        ensure!(!drafts.is_empty(), "at least one question is required");
        let continues_chat = matches!(origin, QuestionOrigin::Chat);
        let delivery = if matches!(origin, QuestionOrigin::Tool(_)) {
            QuestionDelivery::ToolResult
        } else {
            QuestionDelivery::Message
        };
        let task = origin.task();
        let request = creation_request(exchange_id, &origin, &drafts)?;
        let mut connection = self.writer.connection()?;
        let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(task) = task {
            let query = {
                "SELECT json_extract(task,'$.id'), json_extract(task,'$.revision') FROM session WHERE id=?1 AND task IS NOT NULL"
            };
            let current: Option<(String, String)> = transaction
                .query_row(query, [&self.session_id], |row| {
                    Ok((row.get(0)?, row.get(1)?))
                })
                .optional()?;
            ensure!(
                current
                    .as_ref()
                    .is_some_and(|(id, revision)| id == task.id.as_str()
                        && revision == task.revision.as_str()),
                "question task changed before persistence"
            );
        }
        let mut state = journal::load_state(&transaction, &self.session_id)?;
        ensure!(
            !state.cancelled_exchanges.contains(exchange_id),
            "question execution was cancelled"
        );
        if let Some(receipt) = journal::operation(&transaction, &self.session_id, operation_id)? {
            ensure!(
                receipt.request == request,
                "question operation identity was reused"
            );
            let ids = journal::created_questions(
                &transaction,
                &self.session_id,
                exchange_id,
                receipt.revision,
            )?;
            ensure!(
                creation_matches(&ids, operation_id, drafts.len()),
                QuestionCreationReplayError::Incomplete
            );
            return Ok(ids);
        }

        // Append at the session's question order and write only those new records.
        state.opening_tool = call.filter(|call| call.item_id().is_some()).cloned();
        let mut ids = Vec::with_capacity(drafts.len());
        for (index, draft) in drafts.into_iter().enumerate() {
            let id = QuestionId::for_operation(operation_id, index);
            let requirement = draft.requirement;
            let content = content(draft, 1)?;
            if continues_chat && requirement == QuestionRequirement::Required {
                state
                    .chat_continuation
                    .entry(exchange_id.into())
                    .or_insert(ChatContinuation::Waiting);
            }
            ids.push(id.clone());
            state
                .changed_questions
                .insert(state.snapshot.questions.len());
            state.snapshot.questions.push(QuestionRecord {
                id,
                exchange_id: exchange_id.into(),
                task_id: task.map(|task| task.id.as_str().into()),
                phase: task.map(crate::task::Task::phase),
                requirement,
                delivery,
                content,
                previous: Vec::new(),
                resolution: QuestionResolution::Pending,
                discussion: Vec::new(),
            });
        }
        let revision = advance_revision(&mut state)?;
        journal::save(&transaction, &self.session_id, &state)?;
        journal::record_operation(
            &transaction,
            &self.session_id,
            operation_id,
            &request,
            revision,
        )?;
        transaction.commit()?;
        self.changed.send_replace(revision);
        Ok(ids)
    }

    /// Keep the calling tool pending until every question is answered or withdrawn.
    /// Dropping the future releases its answer destinations so later answers use normal delivery.
    #[cfg(test)]
    #[cfg(test)]
    pub(crate) async fn ask_wait(
        &self,
        operation_id: &str,
        exchange_id: &str,
        task: Option<&crate::task::Task>,
        drafts: Vec<QuestionDraft>,
    ) -> Result<Vec<QuestionRecord>> {
        self.ask_wait_authorized(operation_id, exchange_id, task, drafts, None)
            .await
    }

    #[cfg(test)]
    pub(crate) async fn ask_wait_authorized(
        &self,
        operation_id: &str,
        exchange_id: &str,
        task: Option<&crate::task::Task>,
        drafts: Vec<QuestionDraft>,
        authority: Option<&crate::tools::TaskAuthority>,
    ) -> Result<Vec<QuestionRecord>> {
        let ids = (0..drafts.len())
            .map(|index| QuestionId::for_operation(operation_id, index))
            .collect();
        let mut changed = self.changed.subscribe();
        let waiting = QuestionWait::new(self, ids)?;
        let publish = || {
            self.ask(
                operation_id,
                exchange_id,
                QuestionOrigin::Tool(task),
                drafts,
            )
        };
        match authority {
            Some(authority) => authority.commit(publish)?,
            None => publish()?,
        };
        loop {
            let questions = self
                .snapshot()?
                .questions
                .into_iter()
                .filter(|question| waiting.ids.contains(&question.id))
                .collect::<Vec<_>>();
            if questions.iter().all(|question| !question.pending()) {
                return Ok(questions);
            }
            changed
                .changed()
                .await
                .context("question controller closed while waiting for answers")?;
        }
    }

    /// Publish on the mutation owner and retain rollback custody until its wait resource is installed.
    pub(crate) fn prepare_tool_wait(
        self: &std::sync::Arc<Self>,
        operation_id: &str,
        exchange_id: &str,
        task: Option<&crate::task::Task>,
        drafts: Vec<QuestionDraft>,
        authority: Option<&crate::tools::TaskAuthority>,
        call: Option<&crate::exchange::QuestionToolCall>,
    ) -> Result<LocalQuestionWait> {
        let ids = (0..drafts.len())
            .map(|index| QuestionId::for_operation(operation_id, index))
            .collect::<Vec<_>>();
        let changed = self.changed.subscribe();
        let result = self.wait_result(&ids)?;
        self.waiting
            .lock()
            .map_err(|_| anyhow::anyhow!("question wait registry poisoned"))?
            .extend(ids.iter().cloned());
        let wait = LocalQuestionWait {
            observation: Some(QuestionWaitObservation {
                controller: self.clone(),
                result,
                ids,
                changed,
            }),
        };
        let publish = || {
            self.ask_with_tool(
                operation_id,
                exchange_id,
                QuestionOrigin::Tool(task),
                drafts,
                call,
            )
        };
        match authority {
            Some(authority) => authority.commit(publish)?,
            None => publish()?,
        };
        Ok(wait)
    }

    /// Commit observation/fallback evidence before retiring one registered answer destination.
    ///
    /// A closing owner cannot wait for storage to recover, so when its commit fails it releases
    /// the destination without moving the answers; they stay in the canonical discussion.
    pub(crate) fn retire_wait(
        &self,
        ids: &[QuestionId],
        end: &QuestionWaitEnd,
        policy: QuestionWaitPolicy,
    ) -> std::result::Result<Option<Vec<QuestionRecord>>, QuestionWaitError> {
        match (self.retire_wait_durably(ids, end), policy) {
            (Err(_), QuestionWaitPolicy::Closing) => {
                release_waiting(self, ids)?;
                Ok(None)
            }
            (result, _) => result,
        }
    }

    /// Record observed answers and move unobserved ones to the outbox in one transaction.
    fn retire_wait_durably(
        &self,
        ids: &[QuestionId],
        end: &QuestionWaitEnd,
    ) -> std::result::Result<Option<Vec<QuestionRecord>>, QuestionWaitError> {
        // Keep question-store-before-wait-registry order, matching answer admission.
        let mut connection = self
            .writer
            .connection()
            .map_err(|_| QuestionWaitError::StateUnavailable)?;
        let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut state = journal::load_state(&transaction, &self.session_id)
            .map_err(QuestionWaitError::State)?;
        let mut waiting = self
            .waiting
            .lock()
            .map_err(|_| QuestionWaitError::RegistryUnavailable)?;
        if ids.iter().any(|id| !waiting.contains(id)) {
            return Err(QuestionWaitError::RegistryMismatch);
        }
        let previous_observed = state.observed_tool_messages.len();
        let mut result = None;
        let mut result_inserted = false;
        if let QuestionWaitEnd::Observed(report) = end {
            if report.questions.len() != ids.len()
                || report
                    .questions
                    .iter()
                    .zip(ids)
                    .any(|(question, id)| &question.id != id)
            {
                return Err(QuestionWaitError::ObservationMismatch);
            }
            let key = wait_result_key(ids)?;
            if let Some(saved) = state.wait_results.get(&key) {
                result = Some(saved.clone());
            } else {
                result = Some(report.questions.clone());
                state.wait_results.insert(key, report.questions.clone());
                result_inserted = true;
            }
            let retained_report = QuestionWaitReport::observed(
                result
                    .as_ref()
                    .expect("observed wait selects a retained result"),
            );
            for observed in &retained_report.messages {
                if !ids.contains(&observed.question)
                    || !state.snapshot.questions.iter().any(|question| {
                        question.id == observed.question
                            && question.discussion.iter().any(|message| {
                                message.id == observed.message
                                    && matches!(
                                        message.kind,
                                        QuestionMessageKind::Answer
                                            | QuestionMessageKind::Correction
                                    )
                            })
                    })
                {
                    return Err(QuestionWaitError::ObservationMismatch);
                }
                state
                    .observed_tool_messages
                    .insert(observed.message.clone());
            }
        }

        // Recover only messages with no remaining destination and no prior tool-observation receipt.
        // A closing owner recovers them too: answers given while the wait was registered went to
        // that wait rather than the outbox, and the outbox is the only record that survives into
        // the next owner, which admits it at startup. The closing owner itself admits nothing.
        let mut recovered = Vec::new();
        for id in ids.iter().filter(|id| {
            waiting
                .iter()
                .filter(|registered| *registered == *id)
                .count()
                == 1
        }) {
            let question = state
                .snapshot
                .questions
                .iter()
                .find(|question| question.id == *id)
                .ok_or(QuestionWaitError::TargetMissing)?;
            if !task_attribution_is_current(
                &transaction,
                &self.session_id,
                question.task_id.as_deref(),
            )? || state.cancelled_exchanges.contains(&question.exchange_id)
                || matches!(question.resolution, QuestionResolution::Retired { .. })
            {
                continue;
            }
            for message in question.discussion.iter().filter(|message| {
                matches!(
                    message.kind,
                    QuestionMessageKind::Answer | QuestionMessageKind::Correction
                )
            }) {
                if state.observed_tool_messages.contains(&message.id)
                    || state.outbox.iter().any(|pending| pending.id == message.id)
                {
                    continue;
                }
                recovered.push(QuestionOutbox {
                    id: message.id.clone(),
                    question_id: question.id.clone(),
                    task_id: question.task_id.clone(),
                    kind: message.kind,
                    text: message.text.clone(),
                    reply: saved_reply(
                        &transaction,
                        &self.session_id,
                        &state,
                        &question.id,
                        &message.id,
                        message.kind,
                    )
                    .map_err(QuestionWaitError::State)?,
                    additional_replies: Vec::new(),
                });
            }
        }
        let changed = result_inserted
            || previous_observed != state.observed_tool_messages.len()
            || !recovered.is_empty();
        state.outbox.extend(recovered);
        if changed {
            state.snapshot.revision = state
                .snapshot
                .revision
                .checked_add(1)
                .ok_or(QuestionWaitError::RevisionExhausted)?;
            journal::save(&transaction, &self.session_id, &state)
                .map_err(QuestionWaitError::State)?;
        }
        transaction.commit()?;
        release_registered(&mut waiting, ids);
        drop(waiting);
        drop(connection);
        if changed {
            self.changed.send_replace(state.snapshot.revision);
        }
        Ok(result)
    }

    /// Commit an explicit decision or discussion item together with its delivery intent.
    pub(crate) fn apply(&self, command: QuestionCommand) -> Result<QuestionSnapshot> {
        ensure!(
            !command.operation_id.trim().is_empty(),
            "question operation identity is required"
        );
        let encoded = serde_json::to_string(&command)?;
        let operation_id = command.operation_id.clone();
        self.apply_commands(
            operation_id,
            encoded,
            vec![command],
            ReplyGrouping::Individual,
        )
    }

    /// Commit all decisions together; a failed entry discards every staged mutation.
    pub(crate) fn apply_batch(&self, batch: QuestionBatch) -> Result<QuestionSnapshot> {
        let encoded = serde_json::to_string(&batch)?;
        let operation_id = batch.operation_id().to_owned();
        self.apply_commands(
            operation_id,
            encoded,
            batch.into_commands(),
            ReplyGrouping::ByTask,
        )
    }

    /// Retain one exact result and publication for an indivisible mutation.
    fn apply_commands(
        &self,
        operation_id: String,
        encoded: String,
        commands: Vec<QuestionCommand>,
        grouping: ReplyGrouping,
    ) -> Result<QuestionSnapshot> {
        let mut connection = self.writer.connection()?;
        let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        if let Some(receipt) = journal::operation(&transaction, &self.session_id, &operation_id)? {
            ensure!(
                receipt.request == encoded,
                "question operation identity was reused"
            );
            return journal::replay(&transaction, &self.session_id, receipt.revision);
        }
        let mut state = journal::load_state(&transaction, &self.session_id)?;
        let outbox_start = state.outbox.len();
        for command in commands {
            self.apply_to_state(&transaction, &mut state, command)?;
        }
        if matches!(grouping, ReplyGrouping::ByTask) {
            // Preserve task routing while admitting each owner's complete set as one input.
            let pending = state.snapshot.required_pending();
            let mut grouped: Vec<QuestionOutbox> = Vec::new();
            for mut message in state.outbox.split_off(outbox_start) {
                if let forge_provider_api::QuestionReplyResponse::Answer {
                    required_questions_remain,
                    ..
                } = &mut message.reply.response
                {
                    *required_questions_remain = pending;
                }
                if let Some(group) = grouped
                    .iter_mut()
                    .find(|group| group.task_id == message.task_id)
                {
                    group.text.push_str("\n\n");
                    group
                        .text
                        .push_str(&format!("{}: {}", message.reply.question, message.text));
                    group.additional_replies.push(message.reply);
                } else {
                    message.id = format!("{operation_id}:delivery:{}", grouped.len());
                    message.text = format!("{}: {}", message.reply.question, message.text);
                    grouped.push(message);
                }
            }
            state.outbox.extend(grouped);
        }

        // Commit the changed rows and delivery intent before publishing their exact revision.
        let revision = advance_revision(&mut state)?;
        journal::save(&transaction, &self.session_id, &state)?;
        journal::record_operation(
            &transaction,
            &self.session_id,
            &operation_id,
            &encoded,
            revision,
        )?;
        transaction.commit()?;
        self.changed.send_replace(revision);
        Ok(state.snapshot)
    }

    /// Stage one validated action in the transaction's private state.
    fn apply_to_state(&self, connection: &Connection, state: &mut QuestionState, mut command: QuestionCommand) -> Result<()> {
        let other_required_pending = state.snapshot.questions.iter().any(|question| {
            question.id != command.question_id
                && question.requirement == QuestionRequirement::Required
                && question.pending()
        });
        let position = state
            .snapshot
            .questions
            .iter()
            .position(|question| question.id == command.question_id)
            .context("question does not belong to this session")?;
        state.changed_questions.insert(position);
        let question = &mut state.snapshot.questions[position];
        let cancelled = state.cancelled_exchanges.contains(&question.exchange_id);
        ensure!(
            question.content.revision == command.revision,
            "question changed; review its current choices before submitting"
        );
        ensure!(
            !matches!(question.resolution, QuestionResolution::Retired { .. }),
            "question owner is no longer active"
        );
        command.prepare_prompt(self, connection)?;
        let message_id = command.operation_id.clone();
        let mut outbound = None;
        match command.action {
            QuestionAction::Answer { answer } => {
                ensure!(
                    question.pending(),
                    "question already resolved; send a correction instead"
                );
                let text = answer_text(&question.content, &answer)?;
                question.resolution = QuestionResolution::Answered {
                    answer,
                    message_id: message_id.clone(),
                };
                outbound = Some((QuestionMessageKind::Answer, text));
            }
            QuestionAction::Clarify { text } => {
                ensure!(!cancelled, "question execution was cancelled");
                ensure!(question.pending(), "question is no longer pending");
                ensure!(!text.trim().is_empty(), "clarification is empty");
                outbound = Some((QuestionMessageKind::Clarification, text));
            }
            QuestionAction::Correct { text } => {
                ensure!(
                    matches!(question.resolution, QuestionResolution::Answered { .. }),
                    "only an answered question accepts a correction"
                );
                ensure!(!text.trim().is_empty(), "correction is empty");
                outbound = Some((QuestionMessageKind::Correction, text));
            }
            QuestionAction::Dismiss => {
                ensure!(question.pending(), "question is no longer pending");
                ensure!(
                    question.requirement == QuestionRequirement::Optional,
                    "required questions cannot be dismissed"
                );
                question.resolution = QuestionResolution::Dismissed;
            }
            QuestionAction::Reply {
                message_id: parent,
                text,
            } => {
                ensure!(!text.trim().is_empty(), "clarification reply is empty");
                ensure!(
                    question
                        .discussion
                        .iter()
                        .any(|message| message.id == parent
                            && message.kind == QuestionMessageKind::Clarification),
                    "clarification message not found"
                );
                question.discussion.push(QuestionMessage {
                    id: message_id.clone(),
                    kind: QuestionMessageKind::Reply,
                    text,
                    reply_to: Some(parent),
                });
            }
            QuestionAction::Revise { draft } => {
                ensure!(question.pending(), "resolved questions cannot be revised");
                ensure!(
                    draft.requirement == question.requirement,
                    "question requirement cannot change during revision"
                );
                let next = content(
                    draft,
                    question
                        .content
                        .revision
                        .checked_add(1)
                        .context("question revision exhausted")?,
                )?;
                question
                    .previous
                    .push(std::mem::replace(&mut question.content, next));
                state.outbox.retain(|message| {
                    message.reply.question_id != question.id.as_str()
                        && message
                            .additional_replies
                            .iter()
                            .all(|reply| reply.question_id != question.id.as_str())
                });
            }
            QuestionAction::Withdraw { reason } => {
                ensure!(question.pending(), "question is no longer pending");
                ensure!(!reason.trim().is_empty(), "withdrawal reason is required");
                question.resolution = QuestionResolution::Withdrawn { reason };
            }
        }
        if let Some((kind, text)) = outbound {
            question.discussion.push(QuestionMessage {
                id: message_id.clone(),
                kind,
                text: text.clone(),
                reply_to: None,
            });
            // Optional answers remain durable history without authorizing another native turn.
            if cancelled {
                return Ok(());
            }
            let waiting = question.delivery == QuestionDelivery::ToolResult
                && self
                    .waiting
                    .lock()
                    .map_err(|_| anyhow::anyhow!("question wait registry poisoned"))?
                    .contains(&question.id);
            if waiting
                && matches!(
                    kind,
                    QuestionMessageKind::Answer | QuestionMessageKind::Correction
                )
            {
                return Ok(());
            }
            let response = match kind {
                QuestionMessageKind::Clarification => {
                    forge_provider_api::QuestionReplyResponse::Clarification {
                        options: question
                            .content
                            .options
                            .iter()
                            .map(|option| forge_provider_api::QuestionReplyOption {
                                id: option.id.clone(),
                                label: option.label.clone(),
                                description: option.description.clone(),
                                recommended: option.recommended,
                            })
                            .collect(),
                        text: text.clone(),
                        reply_to: None,
                    }
                }
                QuestionMessageKind::Answer => forge_provider_api::QuestionReplyResponse::Answer {
                    answer: text.clone(),
                    required_questions_remain: other_required_pending,
                },
                QuestionMessageKind::Correction => {
                    forge_provider_api::QuestionReplyResponse::Correction {
                        answer: text.clone(),
                        required_questions_remain: other_required_pending,
                    }
                }
                QuestionMessageKind::Reply => {
                    anyhow::bail!("a discussion reply cannot be submitted as a question response")
                }
            };
            let reply = forge_provider_api::QuestionReply {
                question_id: question.id.as_str().to_owned(),
                revision: question.content.revision,
                message_id: message_id.clone(),
                question: question.content.question.clone(),
                response,
            };
            state.outbox.push(QuestionOutbox {
                id: message_id,
                question_id: question.id.clone(),
                task_id: question.task_id.clone(),
                kind,
                text,
                reply,
                additional_replies: Vec::new(),
            });
        }
        Ok(())
    }

    fn update<Output>(
        &self,
        change: impl FnOnce(&mut QuestionState) -> Result<Output>,
    ) -> Result<Output> {
        let mut connection = self.writer.connection()?;
        let transaction = connection.transaction_with_behavior(TransactionBehavior::Immediate)?;
        let mut state = journal::load_state(&transaction, &self.session_id)?;
        let result = change(&mut state)?;
        let revision = advance_revision(&mut state)?;
        journal::save(&transaction, &self.session_id, &state)?;
        transaction.commit()?;
        self.changed.send_replace(revision);
        Ok(result)
    }
}

fn advance_revision(state: &mut QuestionState) -> Result<u64> {
    state.snapshot.revision = state
        .snapshot
        .revision
        .checked_add(1)
        .context("question snapshot revision exhausted")?;
    Ok(state.snapshot.revision)
}

fn validate_question(question: &QuestionRecord) -> Result<()> {
    ensure!(
        !question.exchange_id.is_empty()
            && question.content.revision > 0
            && !question.content.header.trim().is_empty()
            && !question.content.question.trim().is_empty(),
        "invalid persisted question content"
    );
    let mut options = BTreeSet::new();
    for option in &question.content.options {
        ensure!(
            !option.id.is_empty() && !option.label.trim().is_empty() && options.insert(&option.id),
            "invalid persisted question choice"
        );
    }
    if let QuestionResolution::Answered { answer, .. } = &question.resolution {
        answer_text(&question.content, answer)?;
    }
    ensure!(
        !matches!(question.resolution, QuestionResolution::Dismissed)
            || question.requirement == QuestionRequirement::Optional,
        "required question was dismissed"
    );
    Ok(())
}

/// Derive a stable wait receipt key from the exact ordered question identities.
fn wait_result_key(ids: &[QuestionId]) -> std::result::Result<String, QuestionWaitError> {
    Ok(crate::plan::digest(&serde_json::to_vec(ids)?))
}

/// Encode the complete durable creation intent, including answer destination and task attribution.
fn creation_request(
    exchange_id: &str,
    origin: &QuestionOrigin<'_>,
    drafts: &[QuestionDraft],
) -> Result<String> {
    let source = match origin {
        QuestionOrigin::Chat => "chat",
        QuestionOrigin::Task(_) => "task",
        QuestionOrigin::Discussion(_) => "discussion",
        QuestionOrigin::Tool(_) => "tool",
    };
    serde_json::to_string(&(
        2_u8,
        exchange_id,
        source,
        origin.task().map(|task| task.id.as_str()),
        drafts,
    ))
    .map_err(Into::into)
}

fn creation_matches(ids: &[QuestionId], operation_id: &str, expected_count: usize) -> bool {
    let digest = crate::plan::digest(operation_id.as_bytes());
    ids.len() == expected_count
        && ids
            .iter()
            .enumerate()
            .all(|(index, id)| id.0 == format!("{digest}:{index}"))
}

/// Reconstruct one admitted reply without interpreting its old provider-rendered text.
fn saved_reply(
    transaction: &rusqlite::Transaction<'_>,
    session_id: &str,
    state: &QuestionState,
    question_id: &QuestionId,
    message_id: &str,
    kind: QuestionMessageKind,
) -> Result<forge_provider_api::QuestionReply> {
    let question = state
        .snapshot
        .questions
        .iter()
        .find(|question| question.id == *question_id)
        .context("saved question response has no question")?;
    let message = question
        .discussion
        .iter()
        .find(|message| message.id == message_id && message.kind == kind)
        .context("saved question response has no canonical discussion entry")?;
    let revision = journal::operation(transaction, session_id, message_id)?
        .map(|receipt| serde_json::from_str::<QuestionCommand>(&receipt.request))
        .transpose()?
        .map_or(question.content.revision, |command| command.revision);
    let content = std::iter::once(&question.content)
        .chain(question.previous.iter())
        .find(|content| content.revision == revision)
        .context("saved question revision is unavailable")?;
    let required_questions_remain = state.snapshot.questions.iter().any(|other| {
        other.id != *question_id
            && other.requirement == QuestionRequirement::Required
            && other.pending()
    });
    let response = match kind {
        QuestionMessageKind::Answer => forge_provider_api::QuestionReplyResponse::Answer {
            answer: message.text.clone(),
            required_questions_remain,
        },
        QuestionMessageKind::Correction => forge_provider_api::QuestionReplyResponse::Correction {
            answer: message.text.clone(),
            required_questions_remain,
        },
        QuestionMessageKind::Clarification => {
            forge_provider_api::QuestionReplyResponse::Clarification {
                options: content
                    .options
                    .iter()
                    .map(|option| forge_provider_api::QuestionReplyOption {
                        id: option.id.clone(),
                        label: option.label.clone(),
                        description: option.description.clone(),
                        recommended: option.recommended,
                    })
                    .collect(),
                text: message.text.clone(),
                reply_to: message.reply_to.clone(),
            }
        }
        QuestionMessageKind::Reply => {
            anyhow::bail!("saved discussion reply cannot authorize provider input")
        }
    };
    let reply = forge_provider_api::QuestionReply {
        question_id: question_id.as_str().to_owned(),
        revision,
        message_id: message_id.to_owned(),
        question: content.question.clone(),
        response,
    };
    Ok(reply)
}

/// Release live answer destinations when a waiting tool completes or is cancelled.
#[cfg(test)]
struct QuestionWait<'controller> {
    controller: &'controller QuestionController,
    ids: Vec<QuestionId>,
}

/// Keep rollback custody on the owner until a published wait is installed as an owned resource.
pub(crate) struct LocalQuestionWait {
    observation: Option<QuestionWaitObservation>,
}

impl LocalQuestionWait {
    /// Get the question identities registered by this one guard.
    pub(crate) fn question_ids(&self) -> &[QuestionId] {
        &self
            .observation
            .as_ref()
            .expect("local question wait retains observation until ownership transfer")
            .ids
    }

    /// Transfer the registration exactly once into a retirement capability owned by the driver.
    pub(crate) fn into_owned(
        mut self,
        retirement: crate::exchange::QuestionWaitRetirement,
    ) -> OwnedQuestionWait {
        OwnedQuestionWait {
            observation: self
                .observation
                .take()
                .expect("local question wait transfers its observation once"),
            retirement: WaitRetirement::Owner(retirement),
        }
    }

    /// Preserve direct-controller custody only for isolated unit fixtures.
    #[cfg(test)]
    pub(crate) fn into_test_owned(mut self) -> OwnedQuestionWait {
        let observation = self
            .observation
            .take()
            .expect("local question wait transfers its observation once");
        let retirement = LocalWaitRetirement {
            controller: observation.controller.clone(),
            ids: observation.ids.clone(),
        };
        OwnedQuestionWait {
            observation,
            retirement: WaitRetirement::Local(retirement),
        }
    }
}

impl Drop for LocalQuestionWait {
    /// Roll back a registration only while it remains under local mutation-owner custody.
    fn drop(&mut self) {
        if let Some(observation) = &self.observation {
            let _ = release_waiting(&observation.controller, &observation.ids);
        }
    }
}

/// Retain readonly answer observation separately from the authority that retires its destination.
struct QuestionWaitObservation {
    controller: std::sync::Arc<QuestionController>,
    ids: Vec<QuestionId>,
    changed: tokio::sync::watch::Receiver<u64>,
    result: Option<Vec<QuestionRecord>>,
}

impl QuestionWaitObservation {
    /// Observe the exact registered questions without mutating their lifecycle or delivery state.
    async fn answers(&mut self) -> std::result::Result<Vec<QuestionRecord>, QuestionWaitError> {
        if let Some(result) = &self.result {
            return Ok(result.clone());
        }
        loop {
            let questions = self
                .controller
                .snapshot()
                .map_err(QuestionWaitError::State)?
                .questions
                .into_iter()
                .filter(|question| self.ids.contains(&question.id))
                .collect::<Vec<_>>();
            if questions.len() != self.ids.len() {
                return Err(QuestionWaitError::TargetMissing);
            }
            if questions.iter().all(|question| !question.pending()) {
                return Ok(questions);
            }
            self.changed
                .changed()
                .await
                .map_err(|_| QuestionWaitError::ObservationLost)?;
        }
    }
}

/// Keep production retirement owner-reported; fixture-only local retirement cannot enter production.
enum WaitRetirement {
    Owner(crate::exchange::QuestionWaitRetirement),
    #[cfg(test)]
    Local(LocalWaitRetirement),
}

/// Observe a published question wait while its retirement remains exclusively owned by the driver.
pub(crate) struct OwnedQuestionWait {
    observation: QuestionWaitObservation,
    retirement: WaitRetirement,
}

impl OwnedQuestionWait {
    /// Get the committed question identities owned by this answer observation.
    #[cfg(test)]
    pub(crate) fn question_ids(&self) -> &[QuestionId] {
        &self.observation.ids
    }

    /// Report exactly the returned answers before releasing the wait, or terminate on owner loss.
    pub(crate) async fn answers(
        mut self,
    ) -> std::result::Result<Vec<QuestionRecord>, QuestionWaitError> {
        let result = match &mut self.retirement {
            WaitRetirement::Owner(retirement) => tokio::select! {
                biased;
                _ = retirement.closed() => Err(QuestionWaitError::OwnerClosed),
                answers = self.observation.answers() => answers,
            },
            #[cfg(test)]
            WaitRetirement::Local(_) => self.observation.answers().await,
        };
        if let Ok(questions) = &result {
            match &mut self.retirement {
                WaitRetirement::Owner(retirement) => return retirement.observed(questions).await,
                #[cfg(test)]
                WaitRetirement::Local(retirement) => {
                    let stored = retirement.controller.retire_wait(
                        &retirement.ids,
                        &QuestionWaitEnd::Observed(QuestionWaitReport::observed(questions)),
                        QuestionWaitPolicy::Live,
                    )?;
                    retirement.ids.clear();
                    return stored.ok_or(QuestionWaitError::ObservationMismatch);
                }
            }
        }
        result
    }
}

/// Release direct-controller waits only in unit fixtures without an exchange driver.
#[cfg(test)]
struct LocalWaitRetirement {
    controller: std::sync::Arc<QuestionController>,
    ids: Vec<QuestionId>,
}

#[cfg(test)]
impl Drop for LocalWaitRetirement {
    /// Preserve another fixture guard's registration for the same question IDs.
    fn drop(&mut self) {
        let _ = release_waiting(&self.controller, &self.ids);
    }
}

/// Retain the exact canonical messages returned by an answer observation, never later corrections.
pub(crate) struct QuestionWaitReport {
    questions: Vec<QuestionRecord>,
    messages: Vec<ObservedQuestionMessage>,
}

struct ObservedQuestionMessage {
    question: QuestionId,
    message: String,
}

impl QuestionWaitReport {
    /// Capture the answer/correction messages present in the tool's returned question snapshot.
    pub(crate) fn observed(questions: &[QuestionRecord]) -> Self {
        Self {
            questions: questions.to_vec(),
            messages: questions
                .iter()
                .flat_map(|question| {
                    question
                        .discussion
                        .iter()
                        .filter(|message| {
                            matches!(
                                message.kind,
                                QuestionMessageKind::Answer | QuestionMessageKind::Correction
                            )
                        })
                        .map(|message| ObservedQuestionMessage {
                            question: question.id.clone(),
                            message: message.id.clone(),
                        })
                })
                .collect(),
        }
    }
}

/// Distinguish a completed tool observation from abandonment and explicit owner shutdown.
pub(crate) enum QuestionWaitEnd {
    Observed(QuestionWaitReport),
    Abandoned,
    OwnerClosed,
}

/// Select how a failed retirement commit ends: a live owner retries it, a closing owner releases
/// the destination so shutdown cannot wait on storage recovery.
#[derive(Clone, Copy)]
pub(crate) enum QuestionWaitPolicy {
    Live,
    Closing,
}

impl QuestionWaitEnd {
    /// Get the local resource outcome for correlated logs without claiming native SDK receipt.
    pub(crate) fn name(&self) -> &'static str {
        match self {
            Self::Observed(_) => "observed",
            Self::Abandoned => "abandoned",
            Self::OwnerClosed => "owner_closed",
        }
    }
}

/// Preserve wait-resource observation and persistence failures as typed owner facts.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionWaitError {
    #[error("the legacy question wait has no retained response")]
    LegacyResultUnavailable,
    #[error("question wait owner is closed")]
    OwnerClosed,
    #[error("question wait observation ended")]
    ObservationLost,
    #[error("question wait target is missing")]
    TargetMissing,
    #[error("question wait registry is unavailable")]
    RegistryUnavailable,
    #[error("question wait registry does not contain the retained registration")]
    RegistryMismatch,
    #[error("question wait observation does not match its canonical messages")]
    ObservationMismatch,
    #[error("question wait state is unavailable")]
    StateUnavailable,
    #[error("question wait state revision is exhausted")]
    RevisionExhausted,
    #[error("question wait state could not be loaded")]
    State(#[source] anyhow::Error),
    #[error("question wait retirement could not be committed")]
    Storage(#[from] rusqlite::Error),
    #[error("question wait state could not be encoded")]
    Codec(#[from] serde_json::Error),
}

impl QuestionWaitError {
    /// Identify failures that leave an accepted logical response without durable custody.
    pub(crate) fn requires_storage_fence(&self) -> bool {
        match self {
            Self::StateUnavailable
            | Self::State(_)
            | Self::Storage(_)
            | Self::Codec(_)
            | Self::RevisionExhausted
            | Self::RegistryUnavailable => true,
            Self::LegacyResultUnavailable
            | Self::OwnerClosed
            | Self::ObservationLost
            | Self::TargetMissing
            | Self::RegistryMismatch
            | Self::ObservationMismatch => false,
        }
    }
    /// Get a stable diagnostic code without parsing callback or storage text.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::LegacyResultUnavailable => "question_wait_legacy_result_unavailable",
            Self::OwnerClosed => "question_wait_owner_closed",
            Self::ObservationLost => "question_wait_observation_lost",
            Self::TargetMissing => "question_wait_target_missing",
            Self::RegistryUnavailable | Self::RegistryMismatch => {
                "question_wait_registry_unavailable"
            }
            Self::ObservationMismatch => "question_wait_observation_mismatch",
            Self::StateUnavailable | Self::State(_) => "question_wait_state_unavailable",
            Self::RevisionExhausted => "question_wait_revision_exhausted",
            Self::Storage(_) => "question_wait_retirement_failed",
            Self::Codec(_) => "question_wait_encoding_failed",
        }
    }
}

#[cfg(test)]
impl<'controller> QuestionWait<'controller> {
    /// Register all destinations before publishing questions so fast answers cannot bypass the tool.
    fn new(controller: &'controller QuestionController, ids: Vec<QuestionId>) -> Result<Self> {
        controller
            .waiting
            .lock()
            .map_err(|_| anyhow::anyhow!("question wait registry poisoned"))?
            .extend(ids.iter().cloned());
        Ok(Self { controller, ids })
    }
}

#[cfg(test)]
impl Drop for QuestionWait<'_> {
    /// Restore normal message delivery when no live tool owns these answers.
    fn drop(&mut self) {
        let _ = release_waiting(self.controller, &self.ids);
    }
}

/// Release only this guard's registrations, preserving another wait for the same question identities.
fn release_waiting(
    controller: &QuestionController,
    ids: &[QuestionId],
) -> std::result::Result<(), QuestionWaitError> {
    let mut waiting = controller
        .waiting
        .lock()
        .map_err(|_| QuestionWaitError::RegistryUnavailable)?;
    release_registered(&mut waiting, ids);
    Ok(())
}

/// Remove exactly one registration per selected question, preserving independent wait guards.
fn release_registered(waiting: &mut Vec<QuestionId>, ids: &[QuestionId]) {
    for id in ids {
        if let Some(index) = waiting.iter().position(|registered| registered == id) {
            waiting.swap_remove(index);
        }
    }
}

/// Validate task attribution in the same SQLite snapshot as its dependent question operation.
fn task_attribution_is_current(
    connection: &Connection,
    session: &str,
    task: Option<&str>,
) -> rusqlite::Result<bool> {
    let Some(task) = task else {
        return Ok(true);
    };
    let sql = { "SELECT json_extract(task,'$.id') FROM session WHERE id=?1 AND deleted=0" };
    let current: Option<Option<String>> = connection
        .query_row(sql, [session], |row| row.get(0))
        .optional()?;
    Ok(current.flatten().as_deref() == Some(task))
}

fn content(draft: QuestionDraft, revision: u64) -> Result<QuestionContent> {
    ensure!(
        !draft.header.trim().is_empty() && !draft.question.trim().is_empty(),
        "question heading and text are required"
    );
    let mut options = Vec::new();
    for (index, option) in draft.options.into_iter().enumerate() {
        ensure!(!option.label.trim().is_empty(), "choice label is empty");
        options.push(QuestionOption {
            id: format!("{revision}:{index}"),
            label: option.label,
            description: option.description,
            recommended: option.recommended,
        });
    }
    Ok(QuestionContent {
        revision,
        header: draft.header,
        question: draft.question,
        options,
    })
}

/// Format the exact authored answer for delivery and historical display.
pub(crate) fn answer_text(content: &QuestionContent, answer: &QuestionAnswer) -> Result<String> {
    match answer {
        QuestionAnswer::Selected {
            option_id,
            feedback,
        } => {
            let option = content
                .options
                .iter()
                .find(|option| &option.id == option_id)
                .context("selected choice does not belong to this question revision")?;
            Ok(format!(
                "{}{}",
                option.label,
                feedback
                    .as_ref()
                    .map(|text| format!("\n{text}"))
                    .unwrap_or_default()
            ))
        }
        QuestionAnswer::Other { text } => {
            ensure!(!text.trim().is_empty(), "answer is empty");
            Ok(text.clone())
        }
    }
}

/// Retire question gates and queued replies in the event transaction replacing their task.
pub(crate) fn retire_event_task(
    connection: &Connection,
    session_id: &str,
    task_id: &str,
    now_ms: i64,
) -> Result<()> {
    let mut state = journal::load_state(connection, session_id)?;
    if retire_owned_questions(&mut state, task_id) {
        advance_revision(&mut state)?;
        journal::save_event_at(connection, session_id, &state, now_ms)?;
    }
    Ok(())
}

fn retire_owned_questions(state: &mut QuestionState, task_id: &str) -> bool {
    for (position, question) in state.snapshot.questions.iter_mut().enumerate() {
        if question.task_id.as_deref() == Some(task_id) && question.pending() {
            question.resolution = QuestionResolution::Retired {
                reason: "The owning task was cancelled, cleared, or replaced".into(),
            };
            state.changed_questions.insert(position);
        }
    }
    let deliveries = state.outbox.len();
    state
        .outbox
        .retain(|message| message.task_id.as_deref() != Some(task_id));
    !state.changed_questions.is_empty() || state.outbox.len() != deliveries
}

/// Freeze structured user content before admission or delivery chooses its transcript position.
pub(crate) fn input_content(
    input: &forge_provider_api::forge::TurnInput,
    text: &str,
    snapshot: &QuestionSnapshot,
) -> Result<crate::input::UserInputContent> {
    use crate::input::{QuestionReplyContent, UserInputContent};
    use forge_provider_api::{QuestionReplyResponse, forge::TurnKind};
    let responses = match input.kind() {
        TurnKind::CheckResult { result } => {
            return Ok(UserInputContent::CheckResult {
                result: Box::new(result.clone()),
                additional_results: input.check_results().skip(1).cloned().collect(),
            });
        }
        TurnKind::QuestionResponse { response } => std::slice::from_ref(response),
        TurnKind::QuestionBatch { responses } => responses.as_slice(),
        TurnKind::UserMessage { .. }
        | TurnKind::PlanDiscussion { .. }
        | TurnKind::ChecksSetup { .. }
        | TurnKind::PendingQuestions { .. }
        | TurnKind::PlanReviewQuestion { .. }
        | TurnKind::StatusDiff { .. }
        | TurnKind::QuestionsResolved { .. }
        | TurnKind::PlanFeedback { .. }
        | TurnKind::WorkflowAnswers { .. }
        | TurnKind::PlanReview { .. }
        | TurnKind::CheckRepair { .. }
        | TurnKind::ChildResults
        | TurnKind::AgentTask { .. }
        | TurnKind::SessionMessage { .. }
        | TurnKind::PermissionTimeout { .. }
        | TurnKind::TaskStep { .. }
        | TurnKind::Background { .. } => {
            return Ok(UserInputContent::UserText {
                text: text.to_owned(),
            });
        }
    };
    let responses = responses
        .iter()
        .map(|reply| {
            let source = snapshot
                .questions
                .iter()
                .find(|question| question.id.as_str() == reply.question_id)
                .context("input references a missing question")?;
            let content = std::iter::once(&source.content)
                .chain(source.previous.iter())
                .find(|content| content.revision == reply.revision)
                .context("input references a missing question revision")?;
            let text = match &reply.response {
                QuestionReplyResponse::Answer { answer, .. }
                | QuestionReplyResponse::Correction { answer, .. } => answer,
                QuestionReplyResponse::Clarification { text, .. } => text,
            };
            let value = match &source.resolution {
                QuestionResolution::Answered {
                    message_id,
                    answer:
                        QuestionAnswer::Selected {
                            option_id,
                            feedback,
                        },
                } if *message_id == reply.message_id => {
                    let option = content
                        .options
                        .iter()
                        .find(|option| option.id == *option_id)
                        .context("saved answer references a missing option")?;
                    crate::plan::PlanQuestionResponse::Selected {
                        option: option.label.clone(),
                        feedback: feedback.clone(),
                    }
                }
                QuestionResolution::Answered { .. }
                | QuestionResolution::Pending
                | QuestionResolution::Dismissed
                | QuestionResolution::Withdrawn { .. }
                | QuestionResolution::Retired { .. } => {
                    crate::plan::PlanQuestionResponse::Other { text: text.clone() }
                }
            };
            Ok(QuestionReplyContent {
                reply: reply.clone(),
                question: crate::plan::PlanQuestion {
                    id: source.id.as_str().to_owned(),
                    header: content.header.clone(),
                    question: content.question.clone(),
                    allow_freeform: true,
                    options: content
                        .options
                        .iter()
                        .map(|option| crate::plan::PlanQuestionOption {
                            recommended: option.recommended,
                            label: option.label.clone(),
                            description: option.description.clone(),
                        })
                        .collect(),
                },
                value,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(UserInputContent::QuestionResponse { responses })
}

/// The authoritative projected questions at stored-node boundaries within one exchange.
pub(crate) struct QuestionRows {
    by_boundary: BTreeMap<usize, Vec<crate::exchange::ExchangeNode>>,
}

impl QuestionRows {
    /// Prepare the current records of one exchange at their asking or trailing anchor.
    pub(crate) fn for_exchange(
        exchange: &crate::exchange::Exchange,
        questions: &[QuestionRecord],
    ) -> Result<Option<Self>> {
        if questions.is_empty() {
            return Ok(None);
        }
        ensure!(
            questions
                .iter()
                .all(|question| question.exchange_id == exchange.id),
            "question projection received records for a different exchange"
        );
        Self::prepare(exchange, questions, &exchange.question_replies().collect()).map(Some)
    }

    fn prepare<'record>(
        exchange: &crate::exchange::Exchange,
        questions: impl IntoIterator<Item = &'record QuestionRecord>,
        replies: &HashSet<(&str, &str)>,
    ) -> Result<Self> {
        let mut operations = HashMap::new();
        let boundaries: Vec<_> = exchange.question_call_boundaries().collect();
        let mut by_boundary = BTreeMap::<_, Vec<_>>::new();
        let mut trailing = Vec::new();
        for question in questions {
            let operation = question
                .id
                .as_str()
                .rsplit_once(':')
                .map_or(question.id.as_str(), |(operation, _)| operation);
            let next = operations.len();
            let ordinal = *operations.entry(operation).or_insert(next);
            if let QuestionResolution::Answered { message_id, .. } = &question.resolution
                && replies.contains(&(question.id.as_str(), message_id.as_str()))
            {
                continue;
            }
            let row = projected_row(question)?;
            if let Some(&boundary) = boundaries.get(ordinal) {
                by_boundary.entry(boundary).or_default().push(row);
            } else {
                trailing.push(row);
            }
        }
        if !trailing.is_empty() {
            by_boundary
                .entry(exchange.source_node_count())
                .or_default()
                .extend(trailing);
        }
        Ok(Self { by_boundary })
    }

    /// Change only question payloads when their identities and source boundaries still match.
    /// A newly visible, withdrawn, or moved row requires one ordered merge of the source nodes.
    pub(crate) fn apply(mut self, exchange: &mut crate::exchange::Exchange) -> bool {
        let row_count = self.by_boundary.values().map(Vec::len).sum::<usize>();
        let (previous_count, same_position) = {
            let previous = exchange.projected_question_positions();
            let previous_count = previous.len();
            let same_position =
                previous_count == row_count
                    && previous
                        .zip(self.by_boundary.iter().flat_map(|(boundary, rows)| {
                            rows.iter().map(move |row| (*boundary, row))
                        }))
                        .all(|(position, (boundary, row))| {
                            exchange.source_boundary(position) == boundary
                                && exchange.node_list[position].id() == row.id()
                        });
            (previous_count, same_position)
        };
        if same_position {
            let mut changed = false;
            exchange.update_projected_questions(
                self.by_boundary.into_values().flatten(),
                |previous, row| {
                    if !same_question_row(previous, &row) {
                        *previous = row;
                        changed = true;
                    }
                },
            );
            return changed;
        }

        let mut nodes = Vec::with_capacity(exchange.node_list.len() - previous_count + row_count);
        let mut boundary = 0;
        for node in std::mem::take(&mut exchange.node_list) {
            if node.is_projected_question() {
                continue;
            }
            if !node.is_derived() {
                nodes.extend(self.by_boundary.remove(&boundary).into_iter().flatten());
                boundary += 1;
            }
            nodes.push(node);
        }
        nodes.extend(self.by_boundary.into_values().flatten());
        exchange.node_list = nodes.into();
        exchange.reanchor_content();
        true
    }
}

fn same_question_row(
    previous: &crate::exchange::ExchangeNode,
    next: &crate::exchange::ExchangeNode,
) -> bool {
    use crate::exchange::ExchangeNode::QuestionPresented;
    matches!((previous, next),
        (QuestionPresented { question: before, answer: before_answer, .. },
         QuestionPresented { question: after, answer: after_answer, .. })
         if before == after && before_answer == after_answer)
}

fn projected_row(question: &QuestionRecord) -> Result<crate::exchange::ExchangeNode> {
    let mut text = question.content.question.clone();
    for message in &question.discussion {
        let author = match message.kind {
            QuestionMessageKind::Clarification => "You asked",
            QuestionMessageKind::Reply => "Explanation",
            QuestionMessageKind::Answer => continue,
            QuestionMessageKind::Correction => "You corrected",
        };
        text.push_str(&format!("\n\n{author}: {}", message.text));
    }
    let answer = match &question.resolution {
        QuestionResolution::Pending => None,
        QuestionResolution::Answered { answer, .. } => {
            Some(answer_text(&question.content, answer)?)
        }
        QuestionResolution::Dismissed => Some("Dismissed by user".into()),
        QuestionResolution::Withdrawn { reason } | QuestionResolution::Retired { reason } => {
            Some(reason.clone())
        }
    };
    Ok(crate::exchange::ExchangeNode::projected_question(
        question.id.as_str(),
        crate::plan::PlanQuestionSet {
            id: question.id.as_str().into(),
            questions: vec![crate::plan::PlanQuestion {
                id: question.id.as_str().into(),
                header: format!(
                    "{}{}",
                    question.content.header,
                    if question.requirement == QuestionRequirement::Required {
                        " · Required"
                    } else {
                        ""
                    }
                ),
                question: text,
                options: question
                    .content
                    .options
                    .iter()
                    .map(|option| crate::plan::PlanQuestionOption {
                        recommended: option.recommended,
                        label: option.label.clone(),
                        description: option.description.clone(),
                    })
                    .collect(),
                allow_freeform: true,
            }],
        },
        answer,
    ))
}

/// Project retained questions into their originating exchange without changing stored exchanges.
pub(crate) fn project(
    exchanges: &mut [crate::exchange::Exchange],
    snapshot: &QuestionSnapshot,
) -> Result<()> {
    let mut questions = HashMap::<_, Vec<_>>::new();
    for question in &snapshot.questions {
        questions
            .entry(question.exchange_id.as_str())
            .or_default()
            .push(question);
    }
    if questions.is_empty() {
        return Ok(());
    }
    // A delivered reply can belong to a continuation exchange. Its input row owns the answer.
    let replies = exchanges
        .iter()
        .flat_map(|exchange| exchange.question_replies())
        .collect();
    let placements = exchanges
        .iter()
        .map(|exchange| {
            questions
                .remove(exchange.id.as_str())
                .map(|questions| QuestionRows::prepare(exchange, questions, &replies))
                .transpose()
        })
        .collect::<Result<Vec<_>>>()?;
    for (exchange, rows) in exchanges.iter_mut().zip(placements) {
        if let Some(rows) = rows {
            rows.apply(exchange);
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;

    fn question_fixture(exchange_ids: &[&str]) -> Result<tempfile::TempDir> {
        let (root, mut store, _tasks) = crate::task::SessionTaskController::test_goal();
        {
            for id in exchange_ids {
                let mut exchange = crate::storage::test::running_exchange(id);
                exchange.ordinal = store.next_exchange_ordinal(&exchange.session_id)?;
                store.save_event_exchange_opening(&exchange)?;
            }
        }
        Ok(root)
    }

    #[test]
    fn answering_a_question_preserves_its_source_anchor_and_exchange() -> Result<()> {
        use crate::exchange::ExchangeNode;
        use crate::timeline::{TimelineEntry, stream::TimelineStream};
        use forge_provider_api::{InspectableArguments, ItemStart, ToolDescriptor};

        let mut exchange = crate::storage::test::running_exchange("1");
        let root = question_fixture(&[exchange.id.as_str()])?;
        let controller = QuestionController::open(root.path(), &exchange.session_id)?;
        let question = controller
            .ask(
                "ask",
                &exchange.id,
                QuestionOrigin::Chat,
                vec![draft(QuestionRequirement::Required)],
            )?
            .remove(0);
        let turn = crate::turn::test_support::address(&exchange, "turn");
        exchange.start_turn(turn.clone(), 0)?;
        crate::turn::test_support::tool(
            &mut exchange,
            &turn,
            "ask",
            ItemStart::CommandExecution(ToolDescriptor {
                title: "question_ask".into(),
                name: "question_ask".into(),
                semantics: Default::default(),
                arguments: InspectableArguments::new(serde_json::json!({})),
            }),
            [],
            0,
        )?;
        exchange.observe_event(
            &crate::turn::test_support::message(
                &turn,
                "progress",
                Some(forge_provider_api::AgentMessageRole::Commentary),
                "The turn is still running",
            ),
            1,
        )?;
        let mut timeline = TimelineStream::new(exchange.session_id.clone());
        let exchange_id = exchange.id.clone();
        let questions = controller.exchange_questions(&exchange_id)?;
        let rows = QuestionRows::for_exchange(&exchange, &questions)?;
        timeline.update_live_with_questions(
            Some(exchange),
            crate::session::state_machine::SessionPhase::Idle,
            false,
            rows,
        )?;
        let presented = |timeline: &TimelineStream| -> Result<*const ExchangeNode> {
            let Some(TimelineEntry::Exchange { exchange, .. }) = timeline.entry(&exchange_id)
            else {
                anyhow::bail!("expected the question's exchange");
            };
            assert!(matches!(&exchange.node_list[0], ExchangeNode::TurnContent {
                item: crate::turn::TurnItem::Tool { id }, ..
            } if id == "ask"));
            assert!(exchange.node_list[1].is_projected_question());
            assert!(matches!(
                &exchange.node_list[2],
                ExchangeNode::TurnContent {
                    item: crate::turn::TurnItem::Message { .. },
                    ..
                }
            ));
            Ok(std::ptr::from_ref(&exchange.node_list[0]))
        };
        let source_nodes = presented(&timeline)?;
        controller.apply(command(
            &question,
            "answer",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Tabs".into(),
                },
            },
        ))?;
        let questions = controller.exchange_questions(&exchange_id)?;
        let rows = |timeline: &TimelineStream| -> Result<QuestionRows> {
            let Some(TimelineEntry::Exchange { exchange, .. }) = timeline.entry(&exchange_id)
            else {
                anyhow::bail!("expected the question's exchange");
            };
            QuestionRows::for_exchange(exchange, &questions)?.context("question")
        };
        let patch = timeline.update_question_rows(&exchange_id, rows(&timeline)?)?;
        assert_eq!(patch.revision, patch.base_revision + 1);
        assert_eq!(patch.operation.len(), 1);
        assert_eq!(presented(&timeline)?, source_nodes);
        let Some(TimelineEntry::Exchange {
            exchange: displayed,
            ..
        }) = timeline.entry(&exchange_id)
        else {
            anyhow::bail!("expected the updated exchange");
        };
        assert!(
            matches!(&displayed.node_list[1], ExchangeNode::QuestionPresented {
            answer: Some(answer), ..
        } if answer.as_ref() == "Tabs")
        );
        let duplicate = timeline.update_question_rows(&exchange_id, rows(&timeline)?)?;
        assert_eq!(duplicate.revision, patch.revision);
        assert!(duplicate.operation.is_empty());
        Ok(())
    }

    /// Keep partial answers inside a waiting call and fall back to messages after cancellation.
    #[tokio::test]
    async fn waiting_tools_collect_answers_and_release_cancelled_destinations() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let mut pending = Box::pin(controller.ask_wait(
            "wait",
            "1",
            None,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Required),
            ],
        ));
        assert!(futures_util::poll!(pending.as_mut()).is_pending());
        let questions = controller.snapshot()?.questions;
        controller.apply(command(
            &questions[0].id,
            "first-answer",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Tabs".into(),
                },
            },
        ))?;
        assert!(controller.outbox()?.is_empty());
        assert!(futures_util::poll!(pending.as_mut()).is_pending());
        controller.apply(command(
            &questions[1].id,
            "withdraw",
            QuestionAction::Withdraw {
                reason: "The first answer settles this too".into(),
            },
        ))?;
        let answers = pending.await?;
        assert_eq!(answers.len(), 2);
        assert!(answers.iter().all(|question| !question.pending()));
        assert!(controller.ready_chat_continuations()?.is_empty());
        let mut cancelled = Box::pin(controller.ask_wait(
            "cancelled",
            "1",
            None,
            vec![draft(QuestionRequirement::Required)],
        ));
        assert!(futures_util::poll!(cancelled.as_mut()).is_pending());
        let id = controller.snapshot()?.questions[2].id.clone();
        drop(cancelled);
        controller.apply(command(
            &id,
            "late-answer",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Sidebar".into(),
                },
            },
        ))?;
        assert_eq!(controller.outbox()?.len(), 1);
        Ok(())
    }

    /// A partial answer given to a live wait survives the owner closing before the wait ends.
    #[test]
    fn closing_owner_moves_partial_wait_answers_to_the_outbox() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = std::sync::Arc::new(QuestionController::open(root.path(), "session")?);
        let wait = controller.prepare_tool_wait(
            "closing",
            "1",
            None,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Required),
            ],
            None,
            None,
        )?;
        let ids = wait.question_ids().to_vec();
        controller.apply(command(
            &ids[0],
            "partial-answer",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Tabs".into(),
                },
            },
        ))?;
        assert!(
            controller.outbox()?.is_empty(),
            "a live wait owns the answer"
        );
        controller.retire_wait(
            &ids,
            &QuestionWaitEnd::OwnerClosed,
            QuestionWaitPolicy::Closing,
        )?;
        let outbox = controller.outbox()?;
        assert_eq!(outbox.len(), 1, "the partial answer was dropped on close");
        assert_eq!(outbox[0].id, "partial-answer");
        drop(wait);
        let restored = QuestionController::open(root.path(), "session")?;
        assert_eq!(restored.outbox()?.len(), 1);
        Ok(())
    }

    /// A batch resolves every answer in one revision and leaves one durable delivery.
    #[test]
    fn batch_answers_commit_once_and_replay_without_duplicate_delivery() -> Result<()> {
        let root = question_fixture(&["1", "2"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let ids = controller.ask(
            "create-batch",
            "1",
            QuestionOrigin::Chat,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Optional),
            ],
        )?;
        let batch: QuestionBatch = serde_json::from_value(serde_json::json!({
            "operation_id": "answer-batch", "answers": ids.iter().map(|id| serde_json::json!({
                "question_id": id, "revision": 1,
                "action": {"kind": "answer", "answer": {"kind": "other", "text": id.as_str()}}
            })).collect::<Vec<_>>()
        }))?;
        let before = controller.snapshot()?.revision;
        let committed = controller.apply_batch(batch.clone())?;
        assert_eq!(committed.revision, before + 1);
        assert!(
            committed
                .questions
                .iter()
                .all(|question| !question.pending())
        );
        let outbox = controller.outbox()?;
        assert_eq!(outbox.len(), 1);
        assert_eq!(outbox[0].additional_replies.len(), 1);
        assert!(matches!(
            outbox[0].reply.response,
            forge_provider_api::QuestionReplyResponse::Answer {
                required_questions_remain: false,
                ..
            }
        ));
        let replayed = controller.apply_batch(batch.clone())?;
        assert_eq!(
            serde_json::to_value(replayed)?,
            serde_json::to_value(&committed)?
        );
        assert_eq!(controller.outbox()?.len(), 1);
        controller.ask(
            "create-later",
            "2",
            QuestionOrigin::Chat,
            vec![draft(QuestionRequirement::Optional)],
        )?;
        controller.apply(command(
            &ids[0],
            "correct-first",
            QuestionAction::Correct {
                text: "Different answer".into(),
            },
        ))?;
        let reopened = QuestionController::open(root.path(), "session")?;
        let replayed = reopened
            .replay_batch(&batch)?
            .context("durable batch receipt")?;
        assert_eq!(
            serde_json::to_value(replayed)?,
            serde_json::to_value(&committed)?,
        );
        assert_eq!(reopened.snapshot()?.questions.len(), 3);
        let outbox = reopened.outbox()?;
        assert_eq!(outbox.len(), 2);
        assert_eq!(outbox[0].additional_replies.len(), 1);
        Ok(())
    }

    /// Read a live exchange without decoding any other exchange or replay records.
    #[test]
    fn current_question_rows_are_addressed_by_exchange() -> Result<()> {
        let root = question_fixture(&["1", "2"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        controller.ask(
            "first",
            "1",
            QuestionOrigin::Chat,
            vec![draft(QuestionRequirement::Optional)],
        )?;
        let targeted = controller.ask(
            "second",
            "2",
            QuestionOrigin::Chat,
            vec![
                draft(QuestionRequirement::Optional),
                draft(QuestionRequirement::Required),
            ],
        )?;
        let connection = crate::storage::test::raw_connection(root.path())?;
        let corrupt_other_exchange = {
            "UPDATE session_event SET details='{}'
             WHERE session_id=?1 AND exchange_id=1 AND kind='question_opened'"
        };
        assert_eq!(connection.execute(corrupt_other_exchange, ["session"])?, 1);
        let rows = controller.exchange_questions("2")?;
        assert!(rows.iter().map(|question| &question.id).eq(&targeted));
        assert!(controller.exchange_questions("9")?.is_empty());
        assert!(controller.snapshot().is_err());
        Ok(())
    }

    /// A live waiting tool receives the complete commit without duplicate message delivery.
    #[tokio::test]
    async fn batch_answers_release_wait_without_message_delivery() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let mut waiting = Box::pin(controller.ask_wait(
            "wait-batch",
            "1",
            None,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Required),
            ],
        ));
        assert!(futures_util::poll!(waiting.as_mut()).is_pending());
        let snapshot = controller.snapshot()?;
        let batch: QuestionBatch = serde_json::from_value(serde_json::json!({
            "operation_id":"wait-answers", "answers": snapshot.questions.iter().map(|question| serde_json::json!({
                "question_id":question.id, "revision":1,
                "action":{"kind":"answer", "answer":{"kind":"other", "text":"Yes"}}
            })).collect::<Vec<_>>()
        }))?;
        controller.apply_batch(batch)?;
        let answers = waiting.await?;
        assert_eq!(answers.len(), 2);
        assert!(answers.iter().all(|question| !question.pending()));
        assert!(controller.outbox()?.is_empty());
        Ok(())
    }

    /// A stale final entry must not commit the valid first answer or its outbox record.
    #[test]
    fn batch_rejection_preserves_all_questions_and_outbox() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let ids = controller.ask(
            "create-batch",
            "1",
            QuestionOrigin::Chat,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Required),
            ],
        )?;
        let before = serde_json::to_value(controller.snapshot()?)?;
        let batch: QuestionBatch = serde_json::from_value(serde_json::json!({
            "operation_id": "stale-batch", "answers": [
                {"question_id": ids[0], "revision": 1, "action": {"kind":"answer", "answer":{"kind":"other", "text":"first"}}},
                {"question_id": ids[1], "revision": 2, "action": {"kind":"answer", "answer":{"kind":"other", "text":"second"}}}
            ]
        }))?;
        assert!(controller.apply_batch(batch).is_err());
        assert_eq!(serde_json::to_value(controller.snapshot()?)?, before);
        assert!(controller.outbox()?.is_empty());
        let connection = crate::storage::test::raw_connection(root.path())?;
        let refuse_receipt = {
            "CREATE TRIGGER fail_question_receipt BEFORE INSERT ON session_event
             WHEN NEW.kind='question_operation' AND NEW.item_id='failed-receipt'
             BEGIN SELECT RAISE(ABORT, 'test receipt write failed'); END;"
        };
        connection.execute_batch(refuse_receipt)?;
        let answer = command(
            &ids[0],
            "failed-receipt",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "First".into(),
                },
            },
        );
        let failure = controller
            .apply(answer.clone())
            .expect_err("receipt write must fail");
        assert!(format!("{failure:#}").contains("test receipt write failed"));
        assert_eq!(serde_json::to_value(controller.snapshot()?)?, before);
        assert!(controller.outbox()?.is_empty());
        assert!(controller.replay_mutation(&answer)?.is_none());
        Ok(())
    }

    fn draft(requirement: QuestionRequirement) -> QuestionDraft {
        QuestionDraft {
            header: "Layout".into(),
            question: "Which layout?".into(),
            requirement,
            options: vec![crate::plan::PlanQuestionOption {
                recommended: true,
                label: "Tabs".into(),
                description: "Compact navigation".into(),
            }],
        }
    }

    fn command(id: &QuestionId, operation: &str, action: QuestionAction) -> QuestionCommand {
        QuestionCommand {
            operation_id: operation.into(),
            attachments: Vec::new(),
            question_id: id.clone(),
            revision: 1,
            action,
        }
    }

    #[test]
    fn prompt_questions_include_only_open_decisions_at_current_revisions() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let ids = controller.ask(
            "reminder",
            "1",
            QuestionOrigin::Chat,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Optional),
            ],
        )?;
        controller.apply(command(
            &ids[0],
            "answered",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Tabs".into(),
                },
            },
        ))?;
        let mut snapshot = controller.snapshot()?;
        snapshot.questions[1].content.revision = 3;
        let prompt = snapshot.prompt_questions();
        assert_eq!(prompt.questions.len(), 1);
        assert_eq!(prompt.questions[0].id, ids[1].as_str());
        assert_eq!(prompt.questions[0].revision, Some(3));
        assert_eq!(prompt.questions[0].question, "Which layout?");
        snapshot.questions[1].resolution = QuestionResolution::Withdrawn {
            reason: "Already configured".into(),
        };
        assert!(snapshot.prompt_questions().questions.is_empty());
        Ok(())
    }

    #[test]
    fn chat_continuation_waits_for_required_answers_and_is_admitted_once() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let ids = controller.ask(
            "mixed",
            "1",
            QuestionOrigin::Chat,
            vec![
                draft(QuestionRequirement::Required),
                draft(QuestionRequirement::Optional),
            ],
        )?;
        assert!(controller.ready_chat_continuations()?.is_empty());
        controller.apply(command(
            &ids[0],
            "required-answer",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Tabs".into(),
                },
            },
        ))?;
        assert!(
            controller.ready_chat_continuations()?.is_empty(),
            "answer must enter the delivery journal first"
        );
        controller.admitted("required-answer")?;
        assert_eq!(controller.ready_chat_continuations()?, vec!["1"]);
        controller.chat_continuation_admitted("1")?;
        let restored = QuestionController::open(root.path(), "session")?;
        assert!(restored.ready_chat_continuations()?.is_empty());
        restored.chat_continuation_completed("1")?;
        restored.cancel_chat(None)?;
        assert!(
            restored.snapshot()?.questions[1].pending(),
            "cancellation retired a completed request's optional question"
        );
        restored.apply(command(
            &ids[1],
            "late-optional",
            QuestionAction::Answer {
                answer: QuestionAnswer::Other {
                    text: "Compact".into(),
                },
            },
        ))?;
        restored.admitted("late-optional")?;
        assert!(
            restored.ready_chat_continuations()?.is_empty(),
            "late optional answer must not resume completed work"
        );
        Ok(())
    }

    #[test]
    fn input_snapshot_retains_answered_revision_choice_and_reply_identity() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let id = controller
            .ask(
                "ask",
                "1",
                QuestionOrigin::Chat,
                vec![draft(QuestionRequirement::Optional)],
            )?
            .remove(0);
        controller.apply(command(
            &id,
            "answer",
            QuestionAction::Answer {
                answer: QuestionAnswer::Selected {
                    option_id: "1:0".into(),
                    feedback: Some("Keep existing layout".into()),
                },
            },
        ))?;
        let reply = controller.outbox()?.remove(0).reply;
        let mut snapshot = controller.snapshot()?;
        let original = snapshot.questions[0].content.clone();
        snapshot.questions[0].previous.push(original.clone());
        snapshot.questions[0].content.revision += 1;
        snapshot.questions[0].content.options[0].label = "Changed later".into();
        let turn = forge_provider_api::forge::TurnInput::new(
            forge_provider_api::forge::TurnKind::QuestionResponse {
                response: reply.clone(),
            },
        );
        let content = input_content(&turn, "ignored display label", &snapshot)?;
        let crate::input::UserInputContent::QuestionResponse { responses } = &content else {
            panic!("lost question category");
        };
        assert_eq!(responses[0].reply, reply);
        assert_eq!(
            responses[0].question.options[0].label,
            original.options[0].label
        );
        assert_eq!(
            responses[0].value,
            crate::plan::PlanQuestionResponse::Selected {
                option: original.options[0].label.clone(),
                feedback: Some("Keep existing layout".into()),
            }
        );
        let encoded = serde_json::to_value(&content)?;
        assert_eq!(
            serde_json::from_value::<crate::input::UserInputContent>(encoded)?,
            content
        );
        let mut correction = reply.clone();
        correction.message_id = "correction".into();
        correction.response = forge_provider_api::QuestionReplyResponse::Correction {
            answer: "Use a compact layout".into(),
            required_questions_remain: false,
        };
        let correction = input_content(
            &forge_provider_api::forge::TurnInput::new(
                forge_provider_api::forge::TurnKind::QuestionResponse {
                    response: correction,
                },
            ),
            "ignored",
            &snapshot,
        )?;
        let [response] = correction.question_replies() else {
            panic!("expected just the delivered correction");
        };
        assert_eq!(response.reply.question_id, id.as_str());
        assert_eq!(response.reply.message_id, "correction");
        let mut exchanges = vec![serde_json::from_value::<crate::exchange::Exchange>(
            serde_json::json!({
                "id":"1", "session_id":"session", "agent_id":"primary", "ordinal":1,
                "prompt":"question source", "state":"running", "created_at_ms":0,
                "attributed_matches_checkpoint":false, "node_list":[],
                "opening":{"kind":"user", "content":correction}
            }),
        )?];
        project(&mut exchanges, &snapshot)?;
        assert_eq!(
            exchanges[0].node_list.len(),
            1,
            "a correction claimed the original answer"
        );
        exchanges[0].opening = crate::exchange::ExchangeOpening::User {
            content: content.clone(),
        };
        project(&mut exchanges, &snapshot)?;
        assert!(
            exchanges[0].node_list.is_empty(),
            "the admitted answer was projected twice"
        );
        snapshot.questions[0].previous.clear();
        assert!(input_content(&turn, "ignored", &snapshot).is_err());
        Ok(())
    }

    #[test]
    fn clarification_does_not_answer_and_revision_rejects_stale_choices_atomically() -> Result<()> {
        let root = question_fixture(&["1"])?;
        let controller = QuestionController::open(root.path(), "session")?;
        let id = controller
            .ask(
                "ask",
                "1",
                QuestionOrigin::Chat,
                vec![draft(QuestionRequirement::Optional)],
            )?
            .remove(0);
        controller.apply(command(
            &id,
            "clarify",
            QuestionAction::Clarify {
                text: "Does this change existing sessions?".into(),
            },
        ))?;
        controller.apply(command(
            &id,
            "reply",
            QuestionAction::Reply {
                message_id: "clarify".into(),
                text: "Only new sessions change.".into(),
            },
        ))?;
        assert!(controller.snapshot()?.questions[0].pending());
        let mut revised = draft(QuestionRequirement::Optional);
        revised.options[0].label = "Sidebar".into();
        controller.apply(command(
            &id,
            "revise",
            QuestionAction::Revise { draft: revised },
        ))?;
        let before = serde_json::to_value(controller.snapshot()?)?;
        assert!(
            controller
                .apply(command(
                    &id,
                    "stale",
                    QuestionAction::Answer {
                        answer: QuestionAnswer::Selected {
                            option_id: "1:0".into(),
                            feedback: None
                        }
                    }
                ))
                .is_err()
        );
        assert_eq!(before, serde_json::to_value(controller.snapshot()?)?);
        assert_eq!(controller.snapshot()?.questions[0].discussion.len(), 2);
        assert!(controller.outbox()?.is_empty());
        Ok(())
    }
}
