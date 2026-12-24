//! Keep question edits and retry checks on the same session and database transaction.
use forge_exchange::question::{
    QuestionAnswer, QuestionId, QuestionRecord, QuestionResolution, QuestionSnapshot,
};
use forge_exchange::task::{TaskId, TaskRevision};
use rusqlite::{OptionalExtension, Transaction, params};

use crate::identity::row_id;
use crate::{Result, ensure};
use crate::state_code::StateCode;
use super::{display, prompt_context, snapshot};

/// A consistent view of a single session's questions and the operations that changed them.
pub struct QuestionTransaction<'a> {
    transaction: Transaction<'a>,
    session_id: &'a str,
}

/// Digest and committed revision of an idempotent question operation.
pub struct SavedOperation {
    request_digest: String,
    committed_revision: u64,
}

impl SavedOperation {
    /// Check whether the retry carries the same request.
    pub fn matches_digest(&self, digest: &str) -> bool {
        self.request_digest == digest
    }

    /// Read current questions after checking that they include this operation's commit.
    pub fn replay(&self, questions: &QuestionTransaction<'_>) -> Result<QuestionSnapshot> {
        let current = snapshot(&questions.transaction, questions.session_id)?;
        ensure!(
            current.revision >= self.committed_revision,
            "question receipt is ahead of its session revision"
        );
        Ok(current)
    }
}

impl<'a> QuestionTransaction<'a> {
    /// Bind every read and write to the session that started this transaction.
    pub fn new(transaction: Transaction<'a>, session_id: &'a str) -> Self {
        Self { transaction, session_id }
    }

    /// Read a committed receipt by session and operation ID.
    pub fn operation(&self, id: &str) -> Result<Option<SavedOperation>> {
        Ok(self.transaction
            .query_row(
                "SELECT request_digest, committed_revision FROM question_operation
                 WHERE session_id = ?1 AND operation_id = ?2",
                params![self.session_id, id],
                |row| {
                    Ok(SavedOperation {
                        request_digest: row.get(0)?,
                        committed_revision: row.get(1)?,
                    })
                },
            )
            .optional()?)
    }

    /// Read the original ordered IDs that still belong to the exchange.
    pub fn created_questions(
        &self,
        exchange_id: &str,
        operation_id: &str,
        count: usize,
    ) -> Result<Vec<QuestionId>> {
        let mut ids = Vec::with_capacity(count);
        for position in 0..count {
            let id = QuestionId::for_operation(operation_id, position);
            let exists: bool = self.transaction.query_row(
                "SELECT EXISTS(SELECT 1 FROM question WHERE id = ?1 AND exchange_id = ?2)",
                params![display::stored_id(self.session_id, &id), row_id(exchange_id)?],
                |row| row.get(0),
            )?;
            if exists {
                ids.push(id);
            }
        }
        Ok(ids)
    }

    /// Check the saved task and revision before creating a question attributed to it.
    pub fn task_revision_matches(
        &self,
        task_id: &TaskId,
        revision: &TaskRevision,
    ) -> Result<bool> {
        let current: Option<(String, String)> = self.transaction
            .query_row(
                "SELECT json_extract(task,'$.id'), json_extract(task,'$.revision')
                 FROM session WHERE id=?1 AND task IS NOT NULL",
                [self.session_id],
                |row| Ok((row.get(0)?, row.get(1)?)),
            )
            .optional()?;
        Ok(current.is_some_and(|(id, saved)| id == task_id.as_str() && saved == revision.as_str()))
    }

    /// Check whether an answer still belongs to the current task.
    pub fn task_is_current(&self, task_id: Option<&str>) -> Result<bool> {
        let Some(task_id) = task_id else {
            return Ok(true);
        };
        let current: Option<Option<String>> = self.transaction
            .query_row(
                "SELECT json_extract(task,'$.id') FROM session WHERE id=?1 AND deleted=0",
                [self.session_id],
                |row| row.get(0),
            )
            .optional()?;
        Ok(current.flatten().as_deref() == Some(task_id))
    }

    /// Resolve the provider used to expand a skill prompt in a reply.
    pub fn prompt_provider(&self) -> Result<String> {
        let (_, provider) = prompt_context(&self.transaction, self.session_id)?;
        Ok(provider)
    }

    /// Save the new question revision only if its immediate predecessor is current.
    pub fn set_next_revision(&self, revision: u64) -> Result<()> {
        let changed = self.transaction.execute(
            "UPDATE session SET question_revision = ?2
             WHERE id = ?1 AND deleted = 0 AND question_revision = ?2 - 1",
            params![self.session_id, revision],
        )?;
        ensure!(changed == 1, "question revision changed before commit");
        Ok(())
    }

    /// Allocate the next question revision for a clarification on an active session.
    pub fn advance_revision(&self) -> Result<u64> {
        Ok(self.transaction.query_row(
            "UPDATE session SET question_revision = question_revision + 1
             WHERE id = ?1 AND deleted = 0 RETURNING question_revision",
            [self.session_id],
            |row| row.get(0),
        )?)
    }

    /// Append a question before attaching its optional native tool identity.
    pub fn add_question(&self, question: &QuestionRecord, now: i64) -> Result<()> {
        ensure!(question.content.revision == 1, "question must open at revision 1");
        let id = &question.id;
        let (question_set_id, ordinal) = id.operation_group().unwrap_or((id.as_str(), 0));
        display::open(
            &self.transaction,
            display::QuestionOpening {
                session_id: self.session_id,
                exchange_id: row_id(&question.exchange_id)?,
                id,
                question_set_id,
                ordinal,
                display_at_ms: now,
                requirement: question.requirement,
                allow_freeform: true,
                content: &question.content,
            },
        )?;
        self.transaction.execute(
            "UPDATE question SET task_id = ?2, task_phase = ?3, delivery = ?4 WHERE id = ?1",
            params![
                display::stored_id(self.session_id, id),
                question.task_id,
                question.phase.map(|phase| serde_json::to_string(&phase)).transpose()?,
                StateCode(question.answer_route)
            ],
        )?;
        Ok(())
    }

    /// Link a new question to its original tool call.
    pub fn attach_tool(
        &self,
        id: &QuestionId,
        turn: &forge_provider_api::TurnId,
        native_item: &forge_provider_api::ItemId,
        saved_tool_id: Option<i64>,
    ) -> Result<()> {
        self.transaction.execute(
            "UPDATE question SET asking_turn_id = ?2, asking_item_id = ?3, asking_tool_call_id = ?4 WHERE id = ?1",
            params![display::stored_id(self.session_id, id), row_id(turn.as_str())?, native_item.as_str(), saved_tool_id],
        )?;
        Ok(())
    }

    /// Save only the new wording, messages and resolution of an existing question.
    pub fn update_question(
        &self,
        previous: &QuestionRecord,
        question: &QuestionRecord,
        now: i64,
    ) -> Result<()> {
        ensure!(
            previous.id == question.id && previous.exchange_id == question.exchange_id,
            "question changed its identity or originating exchange"
        );
        if previous.content.revision != question.content.revision {
            self.revise(question)?;
        }
        for message in &question.discussion[previous.discussion.len()..] {
            super::save_display_message(
                &self.transaction,
                self.session_id,
                &question.id,
                message,
                question.content.revision,
                now,
            )?;
        }
        if previous.pending() && !question.pending() {
            self.settle(question)?;
        }
        Ok(())
    }

    /// Record the request and its result in the same commit as the changed rows.
    pub fn commit_operation(
        self,
        id: &str,
        request_digest: &str,
        revision: u64,
    ) -> Result<()> {
        self.transaction.execute(
            "INSERT INTO question_operation (session_id, operation_id, request_digest, committed_revision)
             VALUES (?1, ?2, ?3, ?4)",
            params![self.session_id, id, request_digest, revision],
        )?;
        self.commit()
    }

    /// Finish the transaction before publishing the result to live readers.
    pub fn commit(self) -> Result<()> {
        Ok(self.transaction.commit()?)
    }

    /// Persist a revised question and retain its previous wording for prepared replies.
    fn revise(&self, question: &QuestionRecord) -> Result<()> {
        display::revise(&self.transaction, self.session_id, &question.id, &question.content)?;
        self.transaction.execute(
            "UPDATE question SET previous_content_json = ?2 WHERE id = ?1",
            params![
                display::stored_id(self.session_id, &question.id),
                serde_json::to_string(&question.previous)?
            ],
        )?;
        Ok(())
    }

    /// Resolve a guarded pending question row after its answer message commits.
    fn settle(&self, question: &QuestionRecord) -> Result<()> {
        let resolution = match &question.resolution {
            QuestionResolution::Pending => crate::bail!("question resolution is still pending"),
            QuestionResolution::Answered { answer, message_id } => {
                let selected_option_id = match answer {
                    QuestionAnswer::Selected {
                        option_id,
                        feedback,
                    } => {
                        self.transaction.execute(
                            "UPDATE question SET answer_feedback = ?2 WHERE id = ?1",
                            params![display::stored_id(self.session_id, &question.id), feedback],
                        )?;
                        Some(option_id.clone())
                    }
                    QuestionAnswer::Other { .. } => None,
                };
                display::Resolution::Answered {
                    source: display::ResolutionSource::User,
                    selected_option_id,
                    answer_message_id: message_id.clone(),
                    opening_exchange_id: None,
                }
            }
            QuestionResolution::Dismissed => {
                display::Resolution::Dismissed(display::ResolutionSource::User)
            }
            QuestionResolution::Withdrawn { reason } => display::Resolution::Withdrawn(reason.clone()),
            QuestionResolution::Retired { reason } => display::Resolution::Retired(reason.clone()),
        };
        display::resolve(
            &self.transaction,
            self.session_id,
            &question.id,
            question.content.revision,
            &resolution,
        )
    }
}
