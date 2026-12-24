//! Wait for committed answers and release registrations when tools leave.

use std::collections::BTreeMap;
use std::sync::Arc;

use super::{
    AskingTool, QuestionDraft, QuestionId, QuestionMessageKind, QuestionOrigin, QuestionRecord,
    QuestionRuntime, SessionQuestions, pending_replies,
};

/// Release a question registration if it never reaches the session queue.
pub(crate) struct LocalQuestionWait {
    pub(super) wait: Option<WaitingQuestions>,
}

impl LocalQuestionWait {
    /// Get the question identities registered by this one guard.
    pub(crate) fn question_ids(&self) -> &[QuestionId] {
        &self
            .wait
            .as_ref()
            .expect("local question wait retains its registration")
            .ids
    }

    /// Hand the registration to the session queue.
    pub(crate) fn into_owned(
        mut self,
        retirement: crate::session::QuestionWaitRetirement,
    ) -> QuestionWait {
        QuestionWait {
            wait: self
                .wait
                .take()
                .expect("local question wait transfers its registration once"),
            retirement,
        }
    }
}

impl Drop for LocalQuestionWait {
    /// Release the registration if it never transferred to the session queue.
    fn drop(&mut self) {
        if let Some(waiting) = &self.wait {
            let _ = release_waiting(&waiting.questions, &waiting.ids);
        }
    }
}

/// Wait for changes to the registered questions.
pub(super) struct WaitingQuestions {
    questions: Arc<SessionQuestions>,
    ids: Vec<QuestionId>,
    changed: tokio::sync::watch::Receiver<u64>,
    result: Option<Arc<[QuestionRecord]>>,
}

impl WaitingQuestions {
    /// Read the answers for these registered questions.
    pub(super) async fn answers(&mut self) -> std::result::Result<Vec<QuestionRecord>, QuestionWaitError> {
        if let Some(result) = &self.result {
            return Ok(result.to_vec());
        }
        loop {
            if let Some(questions) = self.answered()? {
                return Ok(questions);
            }
            self.changed
                .changed()
                .await
                .map_err(|_| QuestionWaitError::WaitEnded)?;
        }
    }

    fn answered(&self) -> Result<Option<Vec<QuestionRecord>>, QuestionWaitError> {
        let committed = self.questions.committed();
        let mut positions = self.ids.iter()
            .map(|id| committed.by_id.get(id).copied())
            .collect::<Option<Vec<_>>>()
            .ok_or(QuestionWaitError::TargetMissing)?;
        positions.sort_unstable();
        if positions.windows(2).any(|pair| pair[0] == pair[1]) {
            return Err(QuestionWaitError::TargetMissing);
        }
        let questions = positions.into_iter().map(|index| &committed.snapshot.questions[index]);
        if questions.clone().any(QuestionRecord::pending) {
            return Ok(None);
        }
        Ok(Some(questions.cloned().collect()))
    }
}

/// Wait for the registered answers and report them to the session queue.
pub(crate) struct QuestionWait {
    wait: WaitingQuestions,
    retirement: crate::session::QuestionWaitRetirement,
}

impl QuestionWait {
    /// Get the registered question identities.
    #[cfg(test)]
    pub(crate) fn question_ids(&self) -> &[QuestionId] {
        &self.wait.ids
    }

    /// Report the returned answers before releasing the wait.
    pub(crate) async fn answers(
        mut self,
    ) -> std::result::Result<Vec<QuestionRecord>, QuestionWaitError> {
        let answers = tokio::select! {
            biased;
            _ = self.retirement.closed() => return Err(QuestionWaitError::SessionClosed),
            answers = self.wait.answers() => answers?,
        };
        self.retirement.return_answers(answers).await
    }
}

/// Distinguish returned answers from a provider detaching or the session closing.
pub(crate) enum QuestionWaitEnd {
    Returned(Vec<QuestionRecord>),
    Abandoned,
    SessionClosed,
}

/// Release the registration after a failed retirement commit during shutdown.
#[derive(Clone, Copy)]
pub(crate) enum QuestionWaitPolicy {
    Live,
    Closing,
}

/// Report why the wait for answers could not finish.
#[derive(Debug, thiserror::Error)]
pub(crate) enum QuestionWaitError {
    #[error("question session is closed")]
    SessionClosed,
    #[error("question wait ended")]
    WaitEnded,
    #[error("question wait target is missing")]
    TargetMissing,
    #[error("question wait registry is unavailable")]
    RegistryUnavailable,
    #[error("question wait registry does not contain the retained registration")]
    RegistryMismatch,
    #[error("returned answers do not match the registered questions")]
    AnswerMismatch,
    #[error("question wait state is unavailable")]
    StateUnavailable,
    #[error("question wait retirement could not be committed")]
    Storage(#[from] forge_history::StorageError),
}

impl QuestionWaitError {
    /// Identify failures that leave an accepted logical response without durable custody.
    pub(crate) fn requires_storage_fence(&self) -> bool {
        match self {
            Self::StateUnavailable
            | Self::Storage(_)
            | Self::RegistryUnavailable => true,
            Self::SessionClosed
            | Self::WaitEnded
            | Self::TargetMissing
            | Self::RegistryMismatch
            | Self::AnswerMismatch => false,
        }
    }
    /// Get a stable diagnostic code without parsing callback or storage text.
    pub(crate) fn code(&self) -> &'static str {
        match self {
            Self::SessionClosed => "question_wait_owner_closed",
            Self::WaitEnded => "question_wait_observation_lost",
            Self::TargetMissing => "question_wait_target_missing",
            Self::RegistryUnavailable | Self::RegistryMismatch => {
                "question_wait_registry_unavailable"
            }
            Self::AnswerMismatch => "question_wait_observation_mismatch",
            Self::StateUnavailable => "question_wait_state_unavailable",
            Self::Storage(_) => "question_wait_retirement_failed",
        }
    }
}

impl SessionQuestions {
    /// Register a wait before publishing the tool's questions.
    pub(crate) fn prepare_tool_wait(
        self: &Arc<Self>,
        operation_id: &str,
        exchange_id: &str,
        task: Option<&crate::session::tasks::Task>,
        drafts: Vec<QuestionDraft>,
        permit: Option<&crate::session::tasks::TaskCallbackPermit>,
        call: Option<&crate::session::QuestionToolCall>,
    ) -> crate::error::Result<LocalQuestionWait> {
        let ids = (0..drafts.len())
            .map(|index| QuestionId::for_operation(operation_id, index))
            .collect::<Vec<_>>();
        let wait = self.register_tool_wait(ids)?;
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

    /// Register a tool wait and reuse any answers it already returned.
    pub(crate) fn register_tool_wait(
        self: &Arc<Self>,
        ids: Vec<QuestionId>,
    ) -> crate::error::Result<LocalQuestionWait> {
        let changed = self.changed.subscribe();
        let result = self.runtime().wait_results.get(&ids).cloned();
        self.waiting
            .lock()
            .map_err(|_| {
                crate::error::HarnessError::Rejected("question wait registry poisoned".to_owned())
            })?
            .extend(ids.iter().cloned());
        Ok(LocalQuestionWait {
            wait: Some(WaitingQuestions {
                questions: self.clone(),
                ids,
                changed,
                result,
            }),
        })
    }

    /// Record the returned answers or release one tool's registration.
    ///
    /// A closing session cannot wait for storage to recover. A failed commit releases
    /// the registration and leaves the answers in the question discussion.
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

    /// Release the wait and hold its returned replies until tool confirmation.
    fn retire_wait_durably(
        &self,
        ids: &[QuestionId],
        end: &QuestionWaitEnd,
    ) -> std::result::Result<Option<Vec<QuestionRecord>>, QuestionWaitError> {
        // Serialize with answer admission before touching the live registry.
        let mut history = self
            .writer
            .lease()
            .map_err(|_| QuestionWaitError::StateUnavailable)?;
        let transaction = history.edit_questions(&self.session_id)?;
        let mut waiting = self
            .waiting
            .lock()
            .map_err(|_| QuestionWaitError::RegistryUnavailable)?;
        if ids.iter().any(|id| !waiting.contains(id)) {
            return Err(QuestionWaitError::RegistryMismatch);
        }
        let QuestionWaitEnd::Returned(answers) = end else {
            transaction.commit()?;
            release_registered(&mut waiting, ids);
            let revision = *self.changed.borrow();
            self.changed.send_replace(revision);
            return Ok(None);
        };
        if answers.len() != ids.len()
            || answers
                .iter()
                .zip(ids)
                .any(|(question, id)| &question.id != id)
        {
            return Err(QuestionWaitError::AnswerMismatch);
        }
        transaction.commit()?;
        let mut runtime = self.runtime();
        let QuestionRuntime { wait_results, asking_tools, .. } = &mut *runtime;
        let result = wait_results
            .entry(ids.to_vec())
            .or_insert_with(|| Arc::from(answers.as_slice()))
            .clone();
        let mut confirmations = BTreeMap::<&AskingTool, Vec<String>>::new();
        for question in result.iter() {
            let Some(tool) = asking_tools.get(&question.id) else {
                continue;
            };
            let answers = question.discussion.iter().filter(|message| {
                matches!(
                    message.kind,
                    QuestionMessageKind::Answer | QuestionMessageKind::Correction
                )
            });
            for answer in answers {
                confirmations
                    .entry(tool)
                    .or_default()
                    .push(pending_replies::pending_key(&self.session_id, &answer.id));
            }
        }
        for (tool, ids) in confirmations {
            self.pending_inputs.hold_for_tool_confirmation(&tool.turn_id, &tool.item_id, ids);
        }
        drop(runtime);
        release_registered(&mut waiting, ids);
        Ok(Some(result.to_vec()))
    }
}

/// Release only this guard's registrations, preserving another wait for the same question identities.
fn release_waiting(
    questions: &SessionQuestions,
    ids: &[QuestionId],
) -> std::result::Result<(), QuestionWaitError> {
    let mut waiting = questions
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
