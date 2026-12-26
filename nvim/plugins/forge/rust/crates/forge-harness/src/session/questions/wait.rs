//! Wait for committed answers and release registrations when tools leave.

use std::{
    collections::{BTreeMap, HashMap, VecDeque},
    sync::{Arc, Mutex},
};

use futures_util::{FutureExt, StreamExt, future::BoxFuture, stream::FuturesUnordered};
use tokio::{
    sync::{oneshot, watch},
    time::Instant,
};

use crate::session::question_event::QuestionEventError;

use super::{
    AskingTool, QuestionDraft, QuestionId, QuestionMessageKind, QuestionOrigin, QuestionRecord,
    QuestionRuntime, SessionQuestions, pending_replies,
};

/// Production limit on concurrently registered waits in one session.
const MAX_WAITS: usize = 1024;
const FINISH_BUDGET: usize = 32;

type AnswerReply = oneshot::Sender<Result<Vec<QuestionRecord>, QuestionWaitError>>;

/// Identify one process-local wait registration, independently of its persistent question identities.
#[derive(Clone, Copy, Eq, Hash, PartialEq)]
struct WaitId(uuid::Uuid);

/// Keep shutdown and the callback from ending the same wait twice.
enum WaitStatus {
    Open,
    Submitted,
    Closed,
}

/// Wait for the registered answers and report them to the session queue.
#[must_use = "dropping the question wait releases its answer channel"]
pub(crate) struct QuestionWait {
    wait: WaitingQuestions,
    answer_sender: Option<oneshot::Sender<ReturnedAnswers>>,
    session_closed: watch::Receiver<bool>,
    status: Arc<Mutex<WaitStatus>>,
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
            _ = self.session_closed.wait_for(|closed| *closed) => return Err(QuestionWaitError::SessionClosed),
            answers = self.wait.answers() => answers?,
        };
        self.return_answers(answers).await
    }

    /// Record the answers before returning them to the tool callback.
    async fn return_answers(
        &mut self,
        questions: Vec<QuestionRecord>,
    ) -> Result<Vec<QuestionRecord>, QuestionWaitError> {
        let (reply, receipt) = oneshot::channel();
        {
            let mut status = self
                .status
                .lock()
                .map_err(|_| QuestionWaitError::RegistryUnavailable)?;
            match *status {
                WaitStatus::Open => {}
                WaitStatus::Closed => return Err(QuestionWaitError::SessionClosed),
                WaitStatus::Submitted => return Err(QuestionWaitError::AnswerMismatch),
            }
            let sender = self
                .answer_sender
                .take()
                .ok_or(QuestionWaitError::AnswerMismatch)?;
            if sender.send(ReturnedAnswers { questions, reply }).is_err() {
                *status = WaitStatus::Closed;
                return Err(QuestionWaitError::SessionClosed);
            }
            *status = WaitStatus::Submitted;
        }
        tokio::select! {
            biased;
            result = receipt => result.map_err(|_| QuestionWaitError::WaitEnded)?,
            _ = self.session_closed.wait_for(|closed| *closed) => Err(QuestionWaitError::SessionClosed),
        }
    }
}

impl Drop for QuestionWait {
    /// Close the answer channel before shutdown can end this wait.
    fn drop(&mut self) {
        if let Ok(mut status) = self.status.lock() {
            if matches!(*status, WaitStatus::Open) {
                *status = WaitStatus::Submitted;
            }
            drop(self.answer_sender.take());
        }
    }
}

/// Carry the answers and the channel that confirms they were recorded.
struct ReturnedAnswers {
    questions: Vec<QuestionRecord>,
    reply: AnswerReply,
}

/// Keep the question IDs until the session finishes the wait.
struct Registration {
    questions: Vec<QuestionId>,
    status: Arc<Mutex<WaitStatus>>,
}

impl Registration {
    fn close(&self, id: WaitId) -> Result<Option<FinishedWait>, PendingQuestionError> {
        let mut status = self.status.lock().map_err(|_| PendingQuestionError {
            wait_id: id.0,
            error: QuestionWaitError::RegistryUnavailable,
        })?;
        if !matches!(*status, WaitStatus::Open) {
            return Ok(None);
        }
        *status = WaitStatus::Closed;
        Ok(Some(FinishedWait {
            id,
            end: QuestionWaitEnd::SessionClosed,
            reply: None,
        }))
    }
}

/// Keep a finished wait available across failed writes.
struct FinishedWait {
    id: WaitId,
    end: QuestionWaitEnd,
    reply: Option<AnswerReply>,
}

impl FinishedWait {
    /// Keep answers eligible for the outbox if the tool stopped waiting for them.
    fn abandon_if_callback_closed(&mut self) {
        if matches!(self.end, QuestionWaitEnd::Returned(_))
            && self.reply.as_ref().is_some_and(oneshot::Sender::is_closed)
        {
            self.end = QuestionWaitEnd::Abandoned;
            self.reply = None;
        }
    }

    /// Report the error to the callback while keeping the wait available for retry.
    fn fail_callback(&mut self) {
        if let Some(reply) = self.reply.take() {
            let _ = reply.send(Err(QuestionWaitError::StateUnavailable));
        }
    }
}

/// Identify the wait whose retirement failed.
#[derive(Debug, thiserror::Error)]
#[error("question wait {wait_id} retirement failed: {error}")]
pub(in crate::session) struct PendingQuestionError {
    wait_id: uuid::Uuid,
    #[source]
    error: QuestionWaitError,
}

impl PendingQuestionError {
    /// Get the cause of the retirement failure.
    pub(in crate::session) fn error(&self) -> &QuestionWaitError {
        &self.error
    }
}

/// Track live question waits and finish them in order.
pub(in crate::session) struct QuestionWaits {
    policy: QuestionWaitPolicy,
    active: HashMap<WaitId, Registration>,
    outcomes: FuturesUnordered<BoxFuture<'static, FinishedWait>>,
    pending: VecDeque<FinishedWait>,
    session_closed: watch::Sender<bool>,
    retry_at: Option<Instant>,
}

impl Default for QuestionWaits {
    /// Create an empty list of question waits.
    fn default() -> Self {
        Self {
            policy: QuestionWaitPolicy::Live,
            active: HashMap::new(),
            outcomes: FuturesUnordered::new(),
            pending: VecDeque::new(),
            session_closed: watch::channel(false).0,
            retry_at: None,
        }
    }
}

impl QuestionWaits {
    /// Check whether another tool can wait for answers.
    pub(in crate::session) fn has_capacity(&self) -> bool {
        self.active.len() < MAX_WAITS
    }

    /// Reject new or replayed waits when registration is unavailable.
    pub(in crate::session) fn check_registration(&self) -> Result<(), QuestionEventError> {
        if matches!(self.policy, QuestionWaitPolicy::Closing) {
            return Err(QuestionEventError::SessionClosed);
        }
        if !self.has_capacity() {
            return Err(QuestionEventError::WaitCapacity);
        }
        Ok(())
    }

    /// Finish ready waits before another event can send their answers.
    pub(in crate::session) fn update(
        &mut self,
        questions: &SessionQuestions,
    ) -> Result<(), PendingQuestionError> {
        if self
            .retry_at
            .is_some_and(|deadline| Instant::now() < deadline)
        {
            return Ok(());
        }
        self.retry_at = None;
        let result = self.finish_pending(questions);
        if result.is_err() {
            self.retry_at = Some(Instant::now() + std::time::Duration::from_millis(250));
        }
        result
    }

    /// Finish ready waits in order and retain the first failed write for retry.
    fn finish_pending(&mut self, questions: &SessionQuestions) -> Result<(), PendingQuestionError> {
        for _ in 0..FINISH_BUDGET {
            if self.pending.is_empty() {
                let Some(wait) = self.next_finished()? else {
                    break;
                };
                self.pending.push_back(wait);
            }
            self.finish_first(questions)?;
        }
        Ok(())
    }

    fn finish_first(&mut self, questions: &SessionQuestions) -> Result<(), PendingQuestionError> {
        let wait = self.pending.front_mut().expect("a finished wait is queued");
        wait.abandon_if_callback_closed();
        let Some(registration) = self.active.get(&wait.id) else {
            self.pending.pop_front();
            return Ok(());
        };
        let answers = match questions.retire_wait(&registration.questions, &wait.end, self.policy) {
            Ok(answers) => answers,
            Err(error) => {
                // Retry the write without keeping the tool callback blocked.
                wait.fail_callback();
                return Err(PendingQuestionError {
                    wait_id: wait.id.0,
                    error,
                });
            }
        };
        self.active.remove(&wait.id);
        if let Some(wait) = self.pending.pop_front()
            && let Some(reply) = wait.reply
        {
            let _ = reply.send(answers.ok_or(QuestionWaitError::AnswerMismatch));
        }
        Ok(())
    }

    fn next_finished(&mut self) -> Result<Option<FinishedWait>, PendingQuestionError> {
        if let Some(Some(wait)) = self.outcomes.next().now_or_never() {
            return Ok(Some(wait));
        }
        if matches!(self.policy, QuestionWaitPolicy::Closing) {
            for (&id, registration) in &self.active {
                if let Some(wait) = registration.close(id)? {
                    return Ok(Some(wait));
                }
            }
        }
        Ok(None)
    }

    /// Wake when a wait finishes or a retry is due.
    pub(in crate::session) async fn next(&mut self) {
        if let Some(deadline) = self.retry_at {
            tokio::time::sleep_until(deadline).await;
            return;
        }
        if !self.pending.is_empty()
            || matches!(self.policy, QuestionWaitPolicy::Closing) && !self.active.is_empty()
        {
            tokio::task::yield_now().await;
            return;
        }
        if self.outcomes.is_empty() {
            std::future::pending::<()>().await;
            return;
        }
        if let Some(wait) = self.outcomes.next().await {
            self.pending.push_back(wait);
        }
    }

    /// Close live waits immediately and queue their results.
    pub(in crate::session) fn close(&mut self) {
        self.policy = QuestionWaitPolicy::Closing;
        for (&id, registration) in &self.active {
            if let Ok(Some(wait)) = registration.close(id) {
                self.pending.push_back(wait);
            }
        }
        self.session_closed.send_replace(true);
    }

    /// Check whether the session finished all accepted waits.
    pub(in crate::session) fn is_idle(&self) -> bool {
        self.active.is_empty()
    }

    /// Register a wait and hand the tool its answer channel.
    pub(in crate::session) fn register(&mut self, mut local: LocalQuestionWait) -> QuestionWait {
        let id = WaitId(uuid::Uuid::new_v4());
        let wait = local
            .wait
            .take()
            .expect("the local question wait holds its registration");
        let questions = wait.ids.clone();
        let (answer_sender, returned) = oneshot::channel::<ReturnedAnswers>();
        let status = Arc::new(Mutex::new(WaitStatus::Open));
        self.active.insert(
            id,
            Registration {
                questions,
                status: status.clone(),
            },
        );
        self.outcomes.push(
            async move {
                match returned.await {
                    Ok(answers) => FinishedWait {
                        id,
                        end: QuestionWaitEnd::Returned(answers.questions),
                        reply: Some(answers.reply),
                    },
                    Err(_) => FinishedWait {
                        id,
                        end: QuestionWaitEnd::Abandoned,
                        reply: None,
                    },
                }
            }
            .boxed(),
        );
        QuestionWait {
            wait,
            answer_sender: Some(answer_sender),
            session_closed: self.session_closed.subscribe(),
            status,
        }
    }
}

impl Drop for QuestionWaits {
    /// Wake callbacks if the session drops its wait list.
    fn drop(&mut self) {
        self.session_closed.send_replace(true);
    }
}

/// Release a question registration if it never reaches the session queue.
pub(crate) struct LocalQuestionWait {
    pub(super) wait: Option<WaitingQuestions>,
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
    pub(super) ids: Vec<QuestionId>,
    changed: tokio::sync::watch::Receiver<u64>,
    result: Option<Arc<[QuestionRecord]>>,
}

impl WaitingQuestions {
    /// Read the answers for these registered questions.
    pub(super) async fn answers(&mut self) -> Result<Vec<QuestionRecord>, QuestionWaitError> {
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
        let mut positions = self
            .ids
            .iter()
            .map(|id| committed.by_id.get(id).copied())
            .collect::<Option<Vec<_>>>()
            .ok_or(QuestionWaitError::TargetMissing)?;
        positions.sort_unstable();
        if positions.windows(2).any(|pair| pair[0] == pair[1]) {
            return Err(QuestionWaitError::TargetMissing);
        }
        let questions = positions
            .into_iter()
            .map(|index| &committed.snapshot.questions[index]);
        if questions.clone().any(QuestionRecord::pending) {
            return Ok(None);
        }
        Ok(Some(questions.cloned().collect()))
    }
}

/// Distinguish returned answers from a provider detaching or the session closing.
pub(super) enum QuestionWaitEnd {
    Returned(Vec<QuestionRecord>),
    Abandoned,
    SessionClosed,
}

/// Release the registration after a failed retirement commit during shutdown.
#[derive(Clone, Copy)]
pub(super) enum QuestionWaitPolicy {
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
            Self::StateUnavailable | Self::Storage(_) | Self::RegistryUnavailable => true,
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
        task: Option<&crate::task::Task>,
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
    pub(super) fn retire_wait(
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
        let QuestionRuntime {
            wait_results,
            asking_tools,
            ..
        } = &mut *runtime;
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
            self.pending_inputs
                .hold_for_tool_confirmation(&tool.turn_id, &tool.item_id, ids);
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
