//! Track admitted input and native turn results per invocation.
use forge_provider_api::{
    CompletedTurn, InvocationScope, SendAttemptId, ThreadId, TurnId,
    lifecycle::{LifecycleError, SubmissionId},
};
use std::collections::HashMap;

/// How the adapter call that sent an input ended, independently of the native turn result.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum SendResult {
    Pending,
    Accepted,
    NotConsumed,
    Failed,
}
/// Identify why a turn cannot finish.
#[derive(Clone, Debug)]
pub enum SettlementStatus {
    Waiting,
    Ready,
    InputFailed,
}
/// Keep the evidence needed to validate a late event after host settlement.
pub struct InvocationReceipt {
    scope: InvocationScope,
    turn: NativeTurnState,
    submissions: Box<[(SubmissionId, InputState)]>,
}

impl InvocationReceipt {
    /// Get the original invocation without consulting a replacement turn.
    pub fn scope(&self) -> &InvocationScope {
        &self.scope
    }

    /// Check whether a native result was collected.
    pub fn completed(&self) -> bool {
        matches!(self.turn, NativeTurnState::Completed(_))
    }

    /// Check a terminal replay against the original result and its exact input coverage.
    pub fn validate_turn(
        &self,
        thread_id: &ThreadId,
        turn_id: &TurnId,
        completed: Option<&CompletedTurn>,
    ) -> Result<(), LifecycleError> {
        if !self.scope.matches_turn(thread_id, turn_id) {
            return Err(LifecycleError::OwnershipMismatch);
        }
        self.turn.validate_replay(completed)
    }

    /// Match a late send only to its original attempt and recorded disposition.
    pub fn validate_send(
        &self,
        submission: &SubmissionId,
        attempt_id: &SendAttemptId,
        result: SendResult,
    ) -> Result<(), LifecycleError> {
        let (_, input) = self.submissions.iter().find(|(id, _)| id == submission)
            .ok_or_else(|| LifecycleError::UnknownSubmission(submission.clone()))?;
        if &input.attempt_id != attempt_id || input.send_result != result {
            return Err(LifecycleError::SendConflict(submission.clone()));
        }
        Ok(())
    }
}

/// Own one native turn and the exact inputs admitted to it.
pub struct NativeInvocation {
    scope: InvocationScope,
    submissions: HashMap<SubmissionId, InputState>,
    turn: NativeTurnState,
}

impl NativeInvocation {
    /// Start tracking a prompt under its immutable invocation.
    pub fn new(scope: InvocationScope, submission: SubmissionId, attempt_id: SendAttemptId) -> Self {
        Self {
            scope,
            submissions: HashMap::from([(submission, InputState {
                attempt_id,
                send_result: SendResult::Pending,
            })]),
            turn: NativeTurnState::AwaitingStart,
        }
    }

    /// Get the exact invocation for all admitted attempts.
    pub fn scope(&self) -> &InvocationScope {
        &self.scope
    }

    /// Admit a further input only while this invocation can still receive steering.
    pub fn admit(
        &mut self,
        submission: SubmissionId,
        attempt_id: SendAttemptId,
    ) -> Result<(), LifecycleError> {
        if matches!(self.turn, NativeTurnState::Completed(_) | NativeTurnState::NotStarted) {
            return Err(LifecycleError::OwnershipMismatch);
        }
        if self.submissions.contains_key(&submission) {
            return Err(LifecycleError::DuplicateSubmission(submission));
        }
        self.submissions.insert(submission, InputState {
            attempt_id,
            send_result: SendResult::Pending,
        });
        Ok(())
    }

    /// Check whether an admitted send has yet to return.
    pub fn pending(&self) -> bool {
        self.submissions.values().any(|input| input.send_result == SendResult::Pending)
    }

    /// Get the authoritative completion, if one was received.
    pub fn completion(&self) -> Option<&CompletedTurn> {
        match &self.turn {
            NativeTurnState::Completed(completed) => Some(completed),
            NativeTurnState::AwaitingStart | NativeTurnState::Running | NativeTurnState::NotStarted => None,
        }
    }

    /// Record the result only for the exact attempt admitted under this submission.
    pub fn record_send(
        &mut self,
        submission: &SubmissionId,
        attempt_id: &SendAttemptId,
        send_result: SendResult,
    ) -> Result<(), LifecycleError> {
        let completion = match &self.turn {
            NativeTurnState::Completed(completed) => Some(completed),
            _ => None,
        };
        let input = self.submissions.get_mut(submission)
            .ok_or_else(|| LifecycleError::UnknownSubmission(submission.clone()))?;
        if input.attempt_id != *attempt_id
            || (input.send_result != SendResult::Pending
                && input.send_result != send_result
                && !(input.send_result == SendResult::Failed && send_result == SendResult::Accepted))
        {
            return Err(LifecycleError::SendConflict(submission.clone()));
        }
        if send_result == SendResult::Accepted
            && let Some(completed) = completion
            && !completed.result().covered_inputs().iter().any(|covered| covered.submission_id() == submission)
        {
            return Err(LifecycleError::TerminalConflict);
        }
        input.send_result = send_result;
        Ok(())
    }

    /// Record native start independently of input acceptance.
    pub fn started(&mut self, thread_id: &ThreadId, turn_id: &TurnId) -> Result<(), LifecycleError> {
        if !self.scope.matches_turn(thread_id, turn_id) {
            return Err(LifecycleError::OwnershipMismatch);
        }
        match self.turn {
            NativeTurnState::AwaitingStart | NativeTurnState::Running => {
                self.turn = NativeTurnState::Running;
                Ok(())
            }
            NativeTurnState::Completed(_) | NativeTurnState::NotStarted => Err(LifecycleError::TerminalConflict),
        }
    }

    /// Retain the authoritative result after validating every covered attempt.
    pub fn completed(
        &mut self,
        thread_id: &ThreadId,
        turn_id: &TurnId,
        completed: CompletedTurn,
    ) -> Result<(), LifecycleError> {
        if !self.scope.matches_turn(thread_id, turn_id) {
            return Err(LifecycleError::OwnershipMismatch);
        }
        if !matches!(self.turn, NativeTurnState::Running) {
            self.turn.validate_replay(Some(&completed))?;
        }
        self.validate_coverage(&completed)?;
        self.turn = NativeTurnState::Completed(completed);
        Ok(())
    }

    /// Resolve only an operation collected before native start.
    pub fn cancel_unstarted(&mut self) -> bool {
        if matches!(self.turn, NativeTurnState::AwaitingStart) {
            self.turn = NativeTurnState::NotStarted;
        }
        self.not_started()
    }

    /// Identify collection without a native start.
    pub fn not_started(&self) -> bool {
        matches!(self.turn, NativeTurnState::NotStarted)
    }

    /// Require acceptance and exact terminal coverage before host settlement.
    pub fn settlement_status(&self) -> SettlementStatus {
        if self.submissions.values().any(|input| input.send_result == SendResult::Failed) {
            return SettlementStatus::InputFailed;
        }
        if self.active() {
            return SettlementStatus::Waiting;
        }
        SettlementStatus::Ready
    }

    /// Release the active submission index while preserving exact replay evidence.
    pub fn into_receipt(self) -> InvocationReceipt {
        InvocationReceipt {
            scope: self.scope,
            turn: match self.turn {
                NativeTurnState::Completed(result) => NativeTurnState::Completed(result.into_replay()),
                state => state,
            },
            submissions: self.submissions.into_iter().collect(),
        }
    }

    /// Check whether work or delivery evidence remains outstanding.
    pub fn active(&self) -> bool {
        matches!(self.turn, NativeTurnState::Running)
            || self
                .submissions
                .values()
                .any(|input| match input.send_result {
                    SendResult::Pending | SendResult::Failed => true,
                    SendResult::Accepted => {
                        matches!(self.turn, NativeTurnState::AwaitingStart)
                    }
                    SendResult::NotConsumed => false,
                })
    }

    fn validate_coverage(&self, completed: &CompletedTurn) -> Result<(), LifecycleError> {
        let covered = completed.result().covered_inputs();
        if self.submissions.iter().any(|(id, input)| {
            input.send_result == SendResult::Accepted
                && !covered.iter().any(|covered| covered.submission_id() == id)
        }) {
            return Err(LifecycleError::TerminalConflict);
        }
        for covered in covered {
            let id = covered.submission_id();
            let input = self.submissions.get(id)
                .ok_or_else(|| LifecycleError::UnknownSubmission(id.clone()))?;
            if &input.attempt_id != covered.attempt_id() || input.send_result == SendResult::NotConsumed {
                return Err(LifecycleError::SendConflict(id.clone()));
            }
        }
        Ok(())
    }
}

/// Preserve the distinction between native lifecycle and an operation collected before native start.
enum NativeTurnState {
    /// Retain admission while the provider has yet to report a start.
    AwaitingStart,
    /// Retain confirmed native work until the provider returns its result.
    Running,
    /// Preserve the authoritative collected native outcome.
    Completed(CompletedTurn),
    /// Preserve confirmed operation cancellation without inventing a native turn.
    NotStarted,
}

impl NativeTurnState {
    fn validate_replay(&self, completed: Option<&CompletedTurn>) -> Result<(), LifecycleError> {
        match (self, completed) {
            (Self::Completed(previous), Some(result)) if previous == result => Ok(()),
            (Self::AwaitingStart | Self::NotStarted, Some(_)) => Err(LifecycleError::UnknownExecution),
            _ => Err(LifecycleError::TerminalConflict),
        }
    }
}

struct InputState {
    attempt_id: SendAttemptId,
    send_result: SendResult,
}
