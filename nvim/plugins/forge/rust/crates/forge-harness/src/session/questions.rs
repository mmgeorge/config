//! Manage live questions, decisions, and queued provider replies.

use crate::history::question as question_history;
mod ask;
pub(crate) mod batch;
mod decisions;
mod pending_replies;
mod reply;
mod rows;
mod wait;

use crate::session::provider::ThreadScope;
use ask::creation_digest;
pub(crate) use ask::QuestionDraft;
pub(crate) use ask::QuestionOrigin;
pub(crate) use batch::QuestionBatch;
pub(crate) use reply::ReplyAction;
pub(crate) use reply::ReplyContext;
pub(crate) use rows::QuestionRows;
pub(crate) use rows::attach_rows;
pub(crate) use wait::LocalQuestionWait;
pub(crate) use wait::QuestionWait;
pub(crate) use wait::QuestionWaitError;
pub(super) use wait::QuestionWaits;
#[cfg(test)]
use wait::{QuestionWaitEnd, QuestionWaitPolicy};

use std::collections::{BTreeSet, HashMap};
use std::path::Path;
use std::sync::{Arc, Mutex, MutexGuard};

use crate::error::{Context, Result, ensure};
use crate::history::{
    pending_messages::PendingInputs,
    question_cache::{QuestionCache, QuestionIndex},
    writer::HistoryWriter,
};
use forge_history::question::QuestionTransaction;
use serde::{Deserialize, Serialize};

pub(crate) use forge_exchange::question::QuestionAnswer;
pub(crate) use forge_exchange::question::QuestionContent;
pub(crate) use forge_exchange::question::QuestionId;
pub(crate) use forge_exchange::question::QuestionMessage;
pub(crate) use forge_exchange::question::QuestionMessageKind;
pub(crate) use forge_exchange::question::QuestionOption;
pub(crate) use forge_exchange::question::QuestionRecord;
pub(crate) use forge_exchange::question::QuestionRequirement;
pub(crate) use forge_exchange::question::QuestionResolution;
pub(crate) use forge_exchange::question::QuestionSnapshot;
pub(crate) use forge_exchange::question::answer_text;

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
    fn digest(&self) -> Result<String> {
        match self.action {
            QuestionAction::Clarify { .. } => clarification_digest(self),
            _ => Ok(forge_plan::digest_serialized(self)?),
        }
    }

    fn prepare_prompt(&mut self, workspace: &Path) -> Result<()> {
        let text = match &mut self.action {
            QuestionAction::Answer {
                answer: QuestionAnswer::Other { text },
            }
            | QuestionAction::Clarify { text }
            | QuestionAction::Correct { text } => text,
            QuestionAction::Answer {
                answer:
                    QuestionAnswer::Selected {
                        feedback: Some(text),
                        ..
                    },
            } if !text.trim().is_empty() => text,
            _ if self.attachments.is_empty() => return Ok(()),
            _ => crate::error::bail!("only freeform question replies accept attachments"),
        };
        append_question_attachments(text, workspace, &mut self.attachments)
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

/// Retain the committed user reply until the provider confirms receiving it.
#[derive(Clone, Debug)]
pub(crate) struct PendingQuestionReply {
    pub(crate) id: String,
    pub(crate) question_id: QuestionId,
    pub(crate) task_id: Option<String>,
    pub(crate) kind: QuestionMessageKind,
    pub(crate) text: String,
    pub(crate) reply: forge_provider_api::QuestionReply,
    pub(crate) additional_replies: Vec<forge_provider_api::QuestionReply>,
}

/// Mark clarifications so a retry can check whether its recipient is still live.
fn clarification_digest(request: &impl Serialize) -> Result<String> {
    Ok(format!(
        "clarification:{}",
        forge_plan::digest_serialized(request)?
    ))
}

struct QuestionState {
    snapshot: QuestionSnapshot,
    original: Arc<QuestionSnapshot>,
    original_replies: BTreeSet<String>,
    changed_questions: BTreeSet<usize>,
    pending_replies: Vec<PendingQuestionReply>,
}

#[derive(Default)]
struct QuestionRuntime {
    /// Exact live tool-wait answers, keyed by the ordered question identities.
    wait_results: HashMap<Vec<QuestionId>, Arc<[QuestionRecord]>>,
    asking_tools: HashMap<QuestionId, AskingTool>,
    cancelled_exchanges: BTreeSet<String>,
}

#[derive(Clone, Eq, Ord, PartialEq, PartialOrd)]
struct AskingTool {
    exchange_id: String,
    turn_id: String,
    item_id: String,
}

/// Distinguish a mismatched retry from a missing result or storage failure.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionReplayError {
    /// The authenticated call identity already carries different creation input.
    #[error("question call identity was reused for different input")]
    IdentityConflict,
    /// The stored creation record no longer has every promised question identity.
    #[error("question creation receipt is incomplete")]
    Incomplete,
    /// The stored question receipt could not be read or encoded.
    #[error("question creation receipt is unavailable")]
    State(#[from] crate::error::HarnessError),
}

impl From<forge_history::StorageError> for QuestionReplayError {
    fn from(error: forge_history::StorageError) -> Self {
        Self::State(error.into())
    }
}

/// Serialize question changes in their own transaction, without an execution lock.
pub(crate) struct SessionQuestions {
    pending_inputs: Arc<PendingInputs>,
    clarification_operations: Mutex<BTreeSet<String>>,
    writer: HistoryWriter,
    /// Each guard registers once per ID; repeated IDs represent independently owned waits.
    waiting: Mutex<Vec<QuestionId>>,
    runtime: Mutex<QuestionRuntime>,
    cache: Arc<QuestionCache>,
    session_id: String,
    workspace: std::path::PathBuf,
    pub(crate) changed: tokio::sync::watch::Sender<u64>,
}

impl SessionQuestions {
    /// Open session questions with the default provider catalog for tests.
    #[cfg(test)]
    pub(crate) fn open(root: &Path, session_id: &str) -> Result<Self> {
        let writer = HistoryWriter::for_root(root)?;
        let pending_inputs = Arc::default();
        writer.attach_pending(session_id, &pending_inputs)?;
        Self::open_session(session_id, root, None, writer, pending_inputs)
    }

    /// Load committed questions for the selected session and workspace.
    pub(crate) fn open_session(
        session_id: &str,
        workspace: &Path,
        revision: Option<u64>,
        writer: HistoryWriter,
        pending_inputs: Arc<PendingInputs>,
    ) -> Result<Self> {
        let (cache, cancelled_exchanges) = crate::history::question_cache::open_questions(&*writer.lease()?, session_id, revision)?;
        Ok(Self {
            writer,
            pending_inputs,
            clarification_operations: Mutex::new(BTreeSet::new()),
            waiting: Mutex::new(Vec::new()),
            runtime: Mutex::new(QuestionRuntime {
                cancelled_exchanges,
                ..QuestionRuntime::default()
            }),
            changed: cache.changed.clone(),
            cache,
            session_id: session_id.into(),
            workspace: workspace.to_owned(),
        })
    }

    /// Share the current revision without copying the question list or discussion history.
    pub(crate) fn snapshot(&self) -> Arc<QuestionSnapshot> {
        Arc::clone(&self.committed().snapshot)
    }

    /// Capture the editor's structured content before choosing its transcript position.
    pub(crate) fn input_content(
        &self,
        input: &forge_provider_api::forge::TurnInput,
        text: &str,
    ) -> Result<crate::session::input::UserInputContent> {
        use crate::session::input::{QuestionReplyContent, UserInputContent};
        use forge_provider_api::{QuestionReplyResponse, forge::TurnKind};
        let responses = match input.kind() {
            TurnKind::CheckResult { result } => {
                return Ok(UserInputContent::CheckResult {
                    result: Box::new(result.clone()),
                });
            }
            TurnKind::QuestionResponse { response } => std::slice::from_ref(response),
            TurnKind::QuestionBatch { responses } => responses.as_slice(),
            TurnKind::StatusDiff {
                action: forge_provider_api::forge::StatusDiffAction::RequestChanges,
                context,
                ..
            } if context.source.is_some() => {
                return Ok(UserInputContent::StatusChange {
                    text: text.to_owned(),
                    context: Box::new(context.clone()),
                });
            }
            TurnKind::UserMessage { .. }
            | TurnKind::PlanDiscussion { .. }
            | TurnKind::ChecksSetup { .. }
            | TurnKind::PendingQuestions { .. }
            | TurnKind::StatusDiff { .. }
            | TurnKind::PlanReview { .. }
            | TurnKind::SessionMessage { .. }
            | TurnKind::PermissionTimeout { .. }
            | TurnKind::TaskStep { .. }
            | TurnKind::Background { .. } => {
                return Ok(UserInputContent::UserText {
                    text: text.to_owned(),
                });
            }
        };
        let committed = self.committed();
        let responses = responses
            .iter()
            .map(|reply| {
                let source = committed
                    .by_id
                    .get(reply.question_id.as_str())
                    .map(|&index| &committed.snapshot.questions[index])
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

    /// Check whether an exchange has any question records that need display rows.
    pub(crate) fn has_exchange_questions(&self, exchange_id: &str) -> bool {
        self.committed().by_exchange.contains_key(exchange_id)
    }

    /// Get the current question records for one live exchange.
    pub(crate) fn exchange_questions(&self, exchange_id: &str) -> Result<Vec<QuestionRecord>> {
        Ok(self.committed().exchange(exchange_id).cloned().collect())
    }

    /// Keep an exchange open while a required decision or its detached answer needs a turn.
    pub(crate) fn has_required_exchange_work(
        &self,
        exchange_id: &str,
        delivered: &[forge_provider_api::QuestionReply],
    ) -> Result<bool> {
        let detached: Vec<_> = {
            let committed = self.committed();
            let required = committed
                .exchange(exchange_id)
                .filter(|question| question.requirement == QuestionRequirement::Required);
            if required.clone().any(QuestionRecord::pending) {
                return Ok(true);
            }
            required.map(|question| question.id.clone()).collect()
        };
        if detached.is_empty() {
            return Ok(false);
        }
        let replies = pending_replies::list(&self.pending_inputs)?;
        if self.runtime().cancelled_exchanges.contains(exchange_id) {
            return Ok(false);
        }
        Ok(replies.iter().any(|message| {
            message.kind == QuestionMessageKind::Answer
                && std::iter::once(&message.reply)
                    .chain(&message.additional_replies)
                    .any(|reply| {
                        detached.iter().any(|id| id.as_str() == reply.question_id)
                            && !delivered.contains(reply)
                    })
        }))
    }

    /// Get committed question replies available for sending to the provider.
    pub(crate) fn pending_replies(&self) -> Result<Vec<PendingQuestionReply>> {
        let mut replies = pending_replies::list(&self.pending_inputs)?;
        replies.retain(|reply| {
            !self.has_live_wait(&reply.question_id)
                && !self
                    .pending_inputs
                    .awaits_tool_confirmation(&pending_replies::pending_key(
                        &self.session_id,
                        &reply.id,
                    ))
        });
        Ok(replies)
    }

    /// Check whether this reply still belongs to a live provider tool call.
    pub(crate) fn has_live_wait(&self, id: &QuestionId) -> bool {
        self.waiting
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .contains(id)
    }

    /// Check whether the session queued this clarification.
    pub(crate) fn has_clarification_operation(&self, id: &str) -> Result<bool> {
        Ok(self.pending_inputs.is_live()
            && self
                .clarification_operations
                .lock()
                .map_err(|_| {
                    crate::error::HarnessError::Poisoned("clarification operations lock poisoned")
                })?
                .contains(id))
    }

    /// Queue a clarification once for the current recipient.
    pub(crate) fn submit_targeted_clarification(
        &self,
        operation_id: &str,
        message: &crate::session::input::InputMessage,
    ) -> Result<()> {
        #[derive(Serialize)]
        struct TargetedClarification<'a> {
            message: &'a crate::session::input::InputMessage,
        }
        let digest = clarification_digest(&TargetedClarification { message })?;
        let mut history = self.writer.lease()?;
        let transaction = question_history::edit_questions(&mut history, &self.session_id)?;
        ensure!(
            self.pending_inputs.is_live(),
            "clarification recipient is offline"
        );
        if let Some(saved) = transaction.operation(operation_id)? {
            ensure!(
                saved.matches_digest(&digest),
                "clarification operation was reused with different input"
            );
            ensure!(
                self.has_clarification_operation(operation_id)?,
                "clarification was committed by a previous recipient",
            );
            return Ok(());
        }
        let pending = crate::history::pending_messages::PendingMessage::prepare_clarification(
            self.session_id.clone(),
            message,
        )?;
        let revision = transaction.advance_revision()?;
        transaction.commit_operation(operation_id, &digest, revision)?;
        Arc::make_mut(&mut self.committed().snapshot).revision = revision;
        self.pending_inputs.publish(pending);
        self.remember_clarification(operation_id);
        self.changed.send_replace(revision);
        Ok(())
    }

    /// Decide whether a reply batch can run or accompany another turn.
    pub(crate) fn reply_disposition<'a>(
        &self,
        task_id: Option<&str>,
        replies: impl Iterator<Item = &'a forge_provider_api::QuestionReply>,
        context: ReplyContext<'_>,
    ) -> Result<ReplyAction> {
        reply::disposition(self, task_id, replies, context)
    }

    /// Keep task work behind independently runnable answers only.
    pub(crate) fn replies_block_work(&self) -> Result<bool> {
        for reply in self.pending_replies()? {
            let replies = std::iter::once(&reply.reply).chain(&reply.additional_replies);
            if self.reply_disposition(reply.task_id.as_deref(), replies, ReplyContext::Readiness)?
                == ReplyAction::StartTurn
            {
                return Ok(true);
            }
        }
        Ok(false)
    }

    /// Retire an exchange's required questions, whose tools can no longer return an answer.
    ///
    /// Optional questions stay answerable.
    pub(crate) fn cancel_exchange(&self, exchange_id: &str) -> Result<Vec<QuestionRecord>> {
        let mut history = self.writer.lease()?;
        let transaction = question_history::edit_questions(&mut history, &self.session_id)?;
        let original = self.snapshot();
        let revision = next_revision(original.revision)?;
        transaction.set_next_revision(revision)?;
        let now = crate::clock::now_ms();
        let mut unanswered = Vec::new();
        for question in &original.questions {
            if question.exchange_id == exchange_id
                && question.requirement == QuestionRequirement::Required
                && question.pending()
            {
                let mut retired = question.clone();
                retired.resolution = QuestionResolution::Retired {
                    reason: "The chat request was cancelled".into(),
                };
                transaction.update_question(question, &retired, now)?;
                unanswered.push(retired);
            }
        }
        drop(original);
        transaction.commit()?;

        let released = self.runtime().cancel_exchange(exchange_id);
        self.committed().retire_questions(revision, &unanswered);
        self.changed.send_replace(revision);
        for tool in released {
            self.pending_inputs
                .release_tool_confirmation(&tool.turn_id, &tool.item_id);
        }
        Ok(unanswered)
    }

    /// Replay a committed question mutation without requiring the originating invocation to remain live.
    pub(crate) fn replay_mutation(
        &self,
        command: &QuestionCommand,
    ) -> std::result::Result<Option<QuestionSnapshot>, QuestionReplayError> {
        self.replay_operation(&command.operation_id, &command.digest()?)
    }

    /// Replay a committed batch before validating a new decision.
    pub(crate) fn replay_batch(
        &self,
        batch: &QuestionBatch,
    ) -> std::result::Result<Option<QuestionSnapshot>, QuestionReplayError> {
        let digest = forge_plan::digest_serialized(batch).map_err(crate::HarnessError::from)?;
        self.replay_operation(batch.operation_id(), &digest)
    }

    /// Commit an explicit decision or discussion item and queue its replies.
    pub(crate) fn apply(&self, command: QuestionCommand) -> Result<QuestionSnapshot> {
        ensure!(
            !command.operation_id.trim().is_empty(),
            "question operation identity is required"
        );
        let digest = command.digest()?;
        let operation_id = command.operation_id.clone();
        self.apply_commands(
            operation_id,
            digest,
            vec![command],
            decisions::ReplyGrouping::Individual,
        )
    }

    /// Commit all decisions together; a failed entry discards every staged mutation.
    pub(crate) fn apply_batch(&self, batch: QuestionBatch) -> Result<QuestionSnapshot> {
        let digest = forge_plan::digest_serialized(&batch)?;
        let operation_id = batch.operation_id().to_owned();
        self.apply_commands(
            operation_id,
            digest,
            batch.into_commands(),
            decisions::ReplyGrouping::ByTask,
        )
    }

    /// Register a wait before publishing the tool's questions.
    pub(crate) fn prepare_tool_wait(
        self: &Arc<Self>,
        operation_id: &str,
        exchange_id: &str,
        task: Option<&crate::task::Task>,
        drafts: Vec<QuestionDraft>,
        permit: Option<&crate::session::tasks::TaskCallbackPermit>,
        call: Option<&crate::session::QuestionToolCall>,
    ) -> crate::error::Result<LocalQuestionWait> {
        let ids = (0..drafts.len())
            .map(|index| QuestionId::for_operation(operation_id, index))
            .collect::<Vec<_>>();
        let wait = LocalQuestionWait::register(self, ids)?;
        let publish = || {
            self.ask_with_tool(
                operation_id,
                exchange_id,
                QuestionOrigin::Tool(task),
                drafts,
                call,
            )
        };
        match permit {
            Some(permit) => permit.while_current(publish)?,
            None => publish()?,
        };
        Ok(wait)
    }

    /// Set up fixture questions without an associated native tool call.
    #[cfg(test)]
    pub(crate) fn ask(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: Vec<QuestionDraft>,
    ) -> Result<Vec<QuestionId>> {
        self.ask_with_tool(operation_id, exchange_id, origin, drafts, None)
    }

    /// Save the new questions before exposing them to the waiting tool and editor.
    pub(crate) fn ask_with_tool(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: Vec<QuestionDraft>,
        call: Option<&crate::session::QuestionToolCall>,
    ) -> Result<Vec<QuestionId>> {
        ensure!(
            !operation_id.trim().is_empty() && !exchange_id.trim().is_empty(),
            "question operation and exchange identities are required"
        );
        ensure!(!drafts.is_empty(), "at least one question is required");
        let digest = creation_digest(exchange_id, &origin, &drafts)?;
        let mut history = self.writer.lease()?;
        let transaction = question_history::edit_questions(&mut history, &self.session_id)?;
        if let Some(task) = origin.task() {
            ensure!(
                transaction.task_revision_matches(&task.id, &task.revision)?,
                "question task changed before persistence"
            );
        }
        ensure!(
            !self.runtime().cancelled_exchanges.contains(exchange_id),
            "question execution was cancelled"
        );
        if let Some(saved) = transaction.operation(operation_id)? {
            ensure!(
                saved.matches_digest(&digest),
                "question operation identity was reused"
            );
            let ids = transaction.created_questions(exchange_id, operation_id, drafts.len())?;
            ensure!(ids.len() == drafts.len(), QuestionReplayError::Incomplete);
            return Ok(ids);
        }

        let questions = origin.questions(operation_id, exchange_id, drafts)?;
        let revision = next_revision(self.committed().snapshot.revision)?;
        transaction.set_next_revision(revision)?;
        let tool = call.and_then(|call| call.item_id().map(|item| (call, item)));
        if let Some((call, _)) = tool {
            let scope = call.scope();
            ensure!(
                scope.thread().session_id().as_str() == self.session_id
                    && scope.exchange_id.as_str() == exchange_id,
                "question tool changed its original exchange"
            );
        }
        let now = crate::clock::now_ms();
        for question in &questions {
            transaction.add_question(question, now)?;
            if let Some((call, item)) = tool {
                transaction.attach_tool(
                    &question.id,
                    &call.scope().turn_id,
                    item,
                    call.saved_tool_id(),
                )?;
            }
        }
        transaction.commit_operation(operation_id, &digest, revision)?;

        let ids: Vec<_> = questions
            .iter()
            .map(|question| question.id.clone())
            .collect();
        if let Some((call, item)) = tool {
            let asking = AskingTool {
                exchange_id: exchange_id.into(),
                turn_id: call.scope().turn_id.as_str().into(),
                item_id: item.as_str().into(),
            };
            self.runtime()
                .asking_tools
                .extend(ids.iter().map(|id| (id.clone(), asking.clone())));
        }
        self.committed().append(revision, questions);
        self.changed.send_replace(revision);
        Ok(ids)
    }

    /// Replay a creation without requiring the original invocation to remain live.
    pub(crate) fn replay_creation(
        &self,
        operation_id: &str,
        exchange_id: &str,
        origin: QuestionOrigin<'_>,
        drafts: &[QuestionDraft],
    ) -> std::result::Result<Option<Vec<QuestionId>>, QuestionReplayError> {
        let history = self.writer.lease()?;
        let transaction = question_history::read_questions(&history, &self.session_id)?;
        let Some(saved) = transaction.operation(operation_id)? else {
            return Ok(None);
        };
        if !saved.matches_digest(&creation_digest(exchange_id, &origin, drafts)?) {
            return Err(QuestionReplayError::IdentityConflict);
        }
        let ids = transaction.created_questions(exchange_id, operation_id, drafts.len())?;
        if ids.len() != drafts.len() {
            return Err(QuestionReplayError::Incomplete);
        }
        Ok(Some(ids))
    }

    fn position(&self, id: &str) -> Option<usize> {
        self.committed().by_id.get(id).copied()
    }

    fn remember_clarification(&self, operation_id: &str) {
        self.clarification_operations
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .insert(operation_id.to_owned());
    }

    /// Compare the original request with its durable result receipt.
    fn replay_operation(
        &self,
        operation_id: &str,
        digest: &str,
    ) -> std::result::Result<Option<QuestionSnapshot>, QuestionReplayError> {
        let history = self.writer.lease()?;
        let transaction = question_history::read_questions(&history, &self.session_id)?;
        let Some(saved) = transaction.operation(operation_id)? else {
            return Ok(None);
        };
        if !saved.matches_digest(digest) {
            return Err(QuestionReplayError::IdentityConflict);
        }
        Ok(Some(saved.replay(&transaction)?))
    }

    /// Retain one exact result and publication for an indivisible mutation.
    fn apply_commands(
        &self,
        operation_id: String,
        digest: String,
        commands: Vec<QuestionCommand>,
        grouping: decisions::ReplyGrouping,
    ) -> Result<QuestionSnapshot> {
        let clarification = matches!(
            commands.as_slice(),
            [QuestionCommand {
                action: QuestionAction::Clarify { .. },
                ..
            }]
        );
        let mut history = self.writer.lease()?;
        let transaction = question_history::edit_questions(&mut history, &self.session_id)?;
        if let Some(saved) = transaction.operation(&operation_id)? {
            ensure!(
                saved.matches_digest(&digest),
                "question operation identity was reused"
            );
            return Ok(saved.replay(&transaction)?);
        }
        let mut state = self.load_state()?;
        decisions::apply(
            self,
            &transaction,
            &mut state,
            commands,
            &operation_id,
            grouping,
        )?;

        let pending = state.save(&transaction, self)?;
        transaction.commit_operation(&operation_id, &digest, state.snapshot.revision)?;
        self.committed().snapshot = Arc::new(state.snapshot.clone());
        pending.publish(&self.pending_inputs);
        self.changed.send_replace(state.snapshot.revision);
        if clarification {
            self.remember_clarification(&operation_id);
        }
        Ok(state.snapshot)
    }

    fn committed(&self) -> MutexGuard<'_, QuestionIndex> {
        self.cache
            .committed
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn runtime(&self) -> MutexGuard<'_, QuestionRuntime> {
        self.runtime
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    fn load_state(&self) -> Result<QuestionState> {
        let original = self.snapshot();
        let pending_replies = pending_replies::list(&self.pending_inputs)?;
        Ok(QuestionState {
            snapshot: (*original).clone(),
            original,
            original_replies: pending_replies
                .iter()
                .map(|message| message.id.clone())
                .collect(),
            pending_replies,
            changed_questions: BTreeSet::new(),
        })
    }
}

impl QuestionRuntime {
    /// Refuse further questions from the exchange, and get the tools that were asking them.
    fn cancel_exchange(&mut self, exchange_id: &str) -> BTreeSet<AskingTool> {
        let mut released = BTreeSet::new();
        self.asking_tools.retain(|_, tool| {
            if tool.exchange_id == exchange_id {
                released.insert(tool.clone());
                return false;
            }
            true
        });
        self.cancelled_exchanges.insert(exchange_id.to_owned());
        released
    }
}

impl QuestionState {
    fn save(
        &mut self,
        transaction: &QuestionTransaction<'_>,
        questions: &SessionQuestions,
    ) -> Result<pending_replies::PendingChanges> {
        self.snapshot.revision = next_revision(self.snapshot.revision)?;
        transaction.set_next_revision(self.snapshot.revision)?;
        let now = crate::clock::now_ms();
        for &index in &self.changed_questions {
            transaction.update_question(
                &self.original.questions[index],
                &self.snapshot.questions[index],
                now,
            )?;
        }
        pending_replies::pending_changes(questions, self)
    }
}

/// Append the rendered source selections to the answer text.
pub(super) fn append_question_attachments(
    text: &mut String,
    workspace: &Path,
    attachments: &mut Vec<crate::attachment::AttachmentSelection>,
) -> Result<()> {
    let references =
        crate::attachment::render_source_references(workspace, std::mem::take(attachments))?;
    if !references.is_empty() {
        if !text.trim().is_empty() {
            text.push_str("\n\n");
        }
        text.push_str(&references);
    }
    Ok(())
}

fn next_revision(revision: u64) -> Result<u64> {
    revision
        .checked_add(1)
        .context("question snapshot revision exhausted")
}

#[cfg(test)]
mod tests;
