//! Register question waits and finish them outside the session command queue.

use std::{
    collections::{HashMap, VecDeque},
    sync::{Arc, Mutex},
};

use futures_util::{FutureExt, StreamExt, future::BoxFuture, stream::FuturesUnordered};
use tokio::{
    sync::{oneshot, watch},
    time::Instant,
};

use crate::session::questions::{
    LocalQuestionWait, QuestionId, QuestionRecord, QuestionWait, QuestionWaitEnd, QuestionWaitError,
    QuestionWaitPolicy, SessionQuestions,
};

/// Production limit on concurrently registered waits in one session.
const MAX_WAITS: usize = 1024;
const RETIREMENT_BUDGET: usize = 32;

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

/// Return answers or abandon the wait over a dedicated channel.
/// Dropping this capability cannot be rejected by a full caller command/event queue.
#[must_use = "the question wait must retain this retirement capability until it ends"]
pub(crate) struct QuestionWaitRetirement {
    answers: Option<oneshot::Sender<ReturnedAnswers>>,
    session_closed: watch::Receiver<bool>,
    status: Arc<Mutex<WaitStatus>>,
}

impl QuestionWaitRetirement {
    /// Record the answers before returning them to the tool callback.
    pub(crate) async fn return_answers(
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
            let sender = self.answers.take().ok_or(QuestionWaitError::AnswerMismatch)?;
            if sender
                .send(ReturnedAnswers { questions, reply })
                .is_err()
            {
                *status = WaitStatus::Closed;
                return Err(QuestionWaitError::SessionClosed);
            }
            *status = WaitStatus::Submitted;
        }
        tokio::select! {
            biased;
            result = receipt => result.map_err(|_| QuestionWaitError::WaitEnded)?,
            _ = self.closed() => Err(QuestionWaitError::SessionClosed),
        }
    }

    /// Wake when the session closes or drops its wait list.
    pub(crate) async fn closed(&mut self) {
        let _ = self.session_closed.wait_for(|closed| *closed).await;
    }
}

impl Drop for QuestionWaitRetirement {
    /// Close the answer channel before shutdown can end this wait.
    fn drop(&mut self) {
        if let Ok(mut status) = self.status.lock() {
            if matches!(*status, WaitStatus::Open) {
                *status = WaitStatus::Submitted;
            }
            drop(self.answers.take());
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
    fn close(&self, id: WaitId) -> Result<Option<Retirement>, PendingQuestionError> {
        let mut status = self.status.lock().map_err(|_| PendingQuestionError {
            wait_id: id.0,
            error: QuestionWaitError::RegistryUnavailable,
        })?;
        if !matches!(*status, WaitStatus::Open) {
            return Ok(None);
        }
        *status = WaitStatus::Closed;
        Ok(Some(Retirement {
            id,
            end: QuestionWaitEnd::SessionClosed,
            reply: None,
        }))
    }
}

/// Keep a finished wait available across failed writes.
struct Retirement {
    id: WaitId,
    end: QuestionWaitEnd,
    reply: Option<AnswerReply>,
}

impl Retirement {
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
pub(super) struct PendingQuestionError {
    wait_id: uuid::Uuid,
    #[source]
    error: QuestionWaitError,
}

impl PendingQuestionError {
    /// Get the cause of the retirement failure.
    pub(super) fn error(&self) -> &QuestionWaitError {
        &self.error
    }
}

/// Track live question waits and those that still need to be retired.
pub(super) struct QuestionWaits {
    policy: QuestionWaitPolicy,
    active: HashMap<WaitId, Registration>,
    outcomes: FuturesUnordered<BoxFuture<'static, Retirement>>,
    pending: VecDeque<Retirement>,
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
    pub(super) fn has_capacity(&self) -> bool {
        self.active.len() < MAX_WAITS
    }

    /// Register a retry or publish new questions only while a wait slot is available.
    pub(super) fn begin(
        &mut self,
        creation: super::QuestionCreation,
        existing: Option<Vec<QuestionId>>,
        services: &super::SessionServices,
    ) -> Result<QuestionWait, super::QuestionEventError> {
        if matches!(self.policy, QuestionWaitPolicy::Closing) {
            return Err(super::QuestionEventError::SessionClosed);
        }
        if !self.has_capacity() {
            return Err(super::QuestionEventError::WaitCapacity);
        }
        let local = match existing {
            Some(ids) => services.observer.questions.register_tool_wait(ids)
                .map_err(super::QuestionEventError::State)?,
            None => creation.prepare_wait(services)?,
        };
        Ok(self.register(local))
    }

    /// Finish ready waits before another event can send their answers.
    pub(super) fn update(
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
    fn finish_pending(
        &mut self,
        questions: &SessionQuestions,
    ) -> Result<(), PendingQuestionError> {
        for _ in 0..RETIREMENT_BUDGET {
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

    fn finish_first(
        &mut self,
        questions: &SessionQuestions,
    ) -> Result<(), PendingQuestionError> {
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

    fn next_finished(&mut self) -> Result<Option<Retirement>, PendingQuestionError> {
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
    pub(super) async fn next(&mut self) {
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
        if let Some(retired) = self.outcomes.next().await {
            self.pending.push_back(retired);
        }
    }

    /// Close live waits immediately and queue their retirement.
    pub(super) fn close(&mut self) {
        self.policy = QuestionWaitPolicy::Closing;
        for (&id, registration) in &self.active {
            if let Ok(Some(wait)) = registration.close(id) {
                self.pending.push_back(wait);
            }
        }
        self.session_closed.send_replace(true);
    }

    /// Get whether all accepted wait registrations have committed their retirement outcome.
    pub(super) fn is_idle(&self) -> bool {
        self.active.is_empty()
    }

    /// Register a wait and hand the tool its answer channel.
    fn register(&mut self, local: LocalQuestionWait) -> QuestionWait {
        let id = WaitId(uuid::Uuid::new_v4());
        let questions = local.question_ids().to_vec();
        let (answers, returned) = oneshot::channel::<ReturnedAnswers>();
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
                    Ok(answers) => Retirement {
                        id,
                        end: QuestionWaitEnd::Returned(answers.questions),
                        reply: Some(answers.reply),
                    },
                    Err(_) => Retirement {
                        id,
                        end: QuestionWaitEnd::Abandoned,
                        reply: None,
                    },
                }
            }
            .boxed(),
        );
        local.into_owned(QuestionWaitRetirement {
            answers: Some(answers),
            session_closed: self.session_closed.subscribe(),
            status,
        })
    }
}

impl Drop for QuestionWaits {
    /// Wake callbacks if the session drops its wait list.
    fn drop(&mut self) {
        self.session_closed.send_replace(true);
    }
}
